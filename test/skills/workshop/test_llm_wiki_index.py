import contextlib
import importlib.util
import io
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).parents[3] / "skills/workshop/scripts/llm_wiki_index.py"
spec = importlib.util.spec_from_file_location("llm_wiki_index", SCRIPT)
index = importlib.util.module_from_spec(spec)
spec.loader.exec_module(index)

# What Claude Code and Codex actually pass on from a SessionStart hook; asserted
# against directly so that raising MAX_BYTES can't make the tests pass.
TOOL_LIMIT = 10_000


def page(description=None, category=None, extra=()):
    lines = ["---"]
    if description is not None:
        lines.append(f"description: {description}")
    if category is not None:
        lines.append(f"category: {category}")
    lines += ["sources:", "  - https://example.com/a", "  - raw/x.md", *extra, "checked: 2026-11-22", "---", "", "# Body"]
    return "\n".join(lines) + "\n"


class FrontmatterTest(unittest.TestCase):
    def test_lists_comments_and_colons_in_values(self):
        fields = index.frontmatter(page("a: b", "agents", extra=["# a comment", "tags:", "- x", "- y"]))
        self.assertEqual(fields["description"], "a: b")
        self.assertEqual(fields["sources"], ["https://example.com/a", "raw/x.md"])
        self.assertEqual(fields["tags"], ["x", "y"])
        self.assertEqual(fields["checked"], "2026-11-22")

    def test_rejects_what_it_cannot_read_exactly(self):
        cases = {
            "---\ndescription: >\n  folded\n---\n": "block scalars",
            "---\ndescription: one\n  two\n---\n": "wrapped",
            "---\ndescription: x\n\n# Body\ncategory: from-body\n---\n": "not a `key: value`",
            "---\ndescription: x\n- stray\n---\n": "list item outside a list",
            "---\ndescription: x\ndescription: y\n---\n": "repeated key",
            "---\ndescription: x\n": "not closed",
            "# no header\n": "no frontmatter",
        }
        for text, message in cases.items():
            with self.subTest(text=text):
                with self.assertRaises(index.BadPage) as cm:
                    index.frontmatter(text)
                self.assertIn(message, str(cm.exception))


class IndexTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.root = Path(self._tmp.name) / "repo"
        (self.root / ".git").mkdir(parents=True)
        self.wiki = self.root / "llm-wiki"
        self.wiki.mkdir()

    def tearDown(self):
        if self.wiki.is_dir() and not self.wiki.is_symlink():
            self.wiki.chmod(0o755)
        self._tmp.cleanup()

    def write(self, name, text):
        (self.wiki / name).write_text(text, encoding="utf-8")

    def run_main(self, *args, cwd=None):
        out = io.StringIO()
        old = os.getcwd()
        try:
            os.chdir(cwd or self.root)
            with contextlib.redirect_stdout(out):
                code = index.main(list(args))
        finally:
            os.chdir(old)
        return code, out.getvalue()

    def run_script(self, *args):
        """The script as a hook runs it: a separate process, real stdout."""
        p = subprocess.run([sys.executable, str(SCRIPT), *args], cwd=self.root,
                           capture_output=True, timeout=10)
        return p.returncode, p.stdout.decode("utf-8")

    def fill(self, n, description):
        for i in range(n):
            self.write(f"p{i:03}.md", page(description, "agents" if i % 2 else "hosts"))

    def test_groups_by_category_and_shows_only_name_and_description(self):
        self.write("b.md", page("B page", "agents"))
        self.write("a.md", page("A page", "agents"))
        self.write("c.md", page("C page", "hosts"))
        self.write("d.md", page("D page"))
        code, out = self.run_main()
        self.assertEqual(code, 0)
        self.assertEqual(out.splitlines()[1:], [
            "## agents", "- a: A page", "- b: B page",
            "## hosts", "- c: C page",
            "## uncategorized", "- d: D page"])
        self.assertNotIn("example.com", out)

    def test_bounded_header_only(self):
        self.write("long.md", "---\ndescription: " + "x" * index.MAX_FRONTMATTER + "\n---\n")
        (self.wiki / "ok.md").write_bytes(b"---\ndescription: good\n---\n" + b"\xff" * 100_000)
        code, out = self.run_main()
        self.assertEqual(code, 0)
        self.assertIn("long.md: frontmatter exceeds", out)
        self.assertIn("- ok: good", out)

    def test_bad_page_keeps_the_index_and_exit_0(self):
        # Hooks drop stdout on failure, so one bad page must not hide the rest.
        self.write("ok.md", page("Fine", "agents"))
        self.write("nodesc.md", page(None, "agents"))
        code, out = self.run_main()
        self.assertEqual(code, 0)
        self.assertIn("! nodesc.md: no description", out)
        self.assertIn("- ok: Fine", out)
        self.assertEqual(self.run_main("--check")[0], 1)

    def test_skips_dotfiles_raw_and_non_md_but_flags_subdirectories(self):
        (self.wiki / "raw").mkdir()
        (self.wiki / "raw" / "x.md").write_text("no frontmatter\n")
        (self.wiki / "sub").mkdir()
        self.write(".#a.md", "lock")
        self.write("#a.md#", "backup")
        self.write("notes.txt", "x")
        self.write("a.md", page("A page", "agents"))
        code, out = self.run_main()
        self.assertEqual(code, 0)
        self.assertIn("! sub/: pages must be flat; this directory is not indexed", out)
        self.assertEqual(out.count("! "), 1)
        self.assertIn("1 pages", out)

    def test_bad_entries_are_problems_not_crashes(self):
        self.write("ok.md", page("Fine", "agents"))
        os.symlink("loop.md", self.wiki / "loop.md")
        os.symlink("loopdir", self.wiki / "loopdir")
        os.symlink("/nonexistent/x.md", self.wiki / "dangling.md")
        os.mkfifo(self.wiki / "fifo.md")
        (self.wiki / "latin1.md").write_bytes("---\ndescription: caf\xe9\n---\n".encode("latin-1"))
        (self.wiki / os.fsdecode(b"bad\xffname.md")).write_text(page("Odd name", "agents"))
        code, out = self.run_script()
        self.assertEqual(code, 0)
        self.assertIn("- ok: Fine", out)
        self.assertRegex(out, r"! loop\.md: (not a regular file|cannot read)")
        self.assertRegex(out, r"! loopdir: ")
        self.assertIn("! dangling.md: not a regular file", out)
        self.assertIn("! fifo.md: not a regular file", out)
        self.assertIn("! latin1.md: not UTF-8", out)
        self.assertIn("Odd name", out)

    @unittest.skipIf(os.geteuid() == 0, "root can read anything")
    def test_unreadable_wiki_is_reported_with_exit_0(self):
        self.wiki.chmod(0)
        code, out = self.run_script()
        self.assertEqual(code, 0)
        self.assertIn("cannot read", out)
        self.assertEqual(self.run_main("--check")[0], 1)

    def test_page_list_collapses_by_bytes(self):
        self.fill(60, "short")
        _, out = self.run_main()
        self.assertIn("- p000: short", out)
        self.fill(60, "中" * 99)
        _, out = self.run_main()
        self.assertLess(len(out.encode()), TOOL_LIMIT)
        self.assertIn("too many to list", out)
        self.assertIn("- agents: 30", out)
        self.assertIn("- hosts: 30", out)
        self.assertIn("--categories", out.splitlines()[0])

    def test_collapse_boundary(self):
        self.write("a.md", page("x", "agents"))
        pages, problems = index.read_pages(self.wiki)
        full = "\n".join(index.render(self.wiki, pages, problems))
        exact = len(full.encode()) + 1
        self.assertIn("- a: x", "\n".join(index.render(self.wiki, pages, problems, max_bytes=exact)))
        self.assertNotIn("- a: x", "\n".join(index.render(self.wiki, pages, problems, max_bytes=exact - 1)))

    def test_many_problems_are_capped_and_the_index_header_survives(self):
        for i in range(300):
            self.write(f"bad{i:03}.md", "# no header\n")
        self.write("ok.md", page("Fine", "agents"))
        _, out = self.run_main()
        self.assertLess(len(out.encode()), TOOL_LIMIT)
        self.assertTrue(out.startswith("llm-wiki index: 1 pages"))
        self.assertRegex(out, r"\.\.\. and \d+ more problems")
        self.assertIn("- ok: Fine", out)

    def test_problems_count_against_the_page_budget(self):
        self.fill(40, "中" * 60)  # fits alone
        _, out = self.run_main()
        self.assertNotIn("too many to list", out)
        for i in range(60):
            self.write(f"bad{i:03}.md", "# no header\n")
        _, out = self.run_main()
        self.assertLessEqual(len(out.encode()), index.MAX_BYTES)
        self.assertIn("too many to list", out)
        self.assertIn("! bad000.md: no frontmatter", out)

    def test_many_categories_are_capped(self):
        for i in range(400):
            self.write(f"p{i:03}.md", page(f"page {i}", f"a-rather-long-category-name-{i:03}"))
        _, out = self.run_main()
        self.assertLess(len(out.encode()), TOOL_LIMIT)
        self.assertRegex(out, r"\.\.\. and \d+ more categories \(see --categories\)")
        _, out = self.run_main("--categories")
        self.assertTrue(out.startswith("llm-wiki index: 400 pages in 400 categories"))
        self.assertIn("- a-rather-long-category-name-399: 1", out)
        self.assertNotIn("more categories", out)

    def test_category_option_filters_and_is_never_collapsed(self):
        self.fill(60, "中" * 99)
        self.write("other.md", page("Other", "misc"))
        _, out = self.run_main("--category", "hosts")
        self.assertTrue(out.startswith("llm-wiki index: 30 pages in category 'hosts'"))
        self.assertIn("- p000: " + "中" * 99, out)
        self.assertNotIn("- p001:", out)
        self.assertNotIn("Other", out)
        self.assertNotIn("too many to list", out)
        _, out = self.run_main("--category", "nope")
        self.assertIn("categories: agents, hosts, misc", out)

    def test_default_is_the_repo_roots_llm_wiki_only(self):
        self.write("a.md", page("A page", "agents"))
        nested = self.root / "src" / "llm-wiki"
        nested.mkdir(parents=True)
        (nested / "n.md").write_text(page("Nested", "agents"))
        code, out = self.run_main(cwd=nested)
        self.assertEqual(code, 0)
        self.assertIn("- a: A page", out)
        self.assertNotIn("Nested", out)

    def test_outside_a_repo_prints_nothing_even_with_llm_wiki_above(self):
        plain = Path(self._tmp.name) / "plain"
        (plain / "llm-wiki").mkdir(parents=True)
        (plain / "llm-wiki" / "a.md").write_text(page("Stray", "agents"))
        (plain / "deeper").mkdir()
        self.assertEqual(self.run_main(cwd=plain / "deeper"), (0, ""))

    def test_repo_without_llm_wiki_prints_nothing(self):
        other = Path(self._tmp.name) / "other"
        (other / ".git").mkdir(parents=True)
        self.assertEqual(self.run_main(cwd=other), (0, ""))

    def test_missing_given_path_says_so_but_is_not_a_problem(self):
        (self.root / "afile").write_text("x")
        os.symlink("/nonexistent", self.root / "dangling")
        for path in ["typo", "afile", "dangling"]:
            for extra in [(), ("--check",)]:
                with self.subTest(path=path, extra=extra):
                    code, out = self.run_main(str(self.root / path), *extra)
                    self.assertEqual(code, 0)
                    self.assertEqual(out, f"llm-wiki: nothing at {self.root / path}\n")

    def test_automatic_index_does_not_follow_links_out_of_the_repo(self):
        other = Path(self._tmp.name) / "other"
        other.mkdir()
        (other / "page.md").write_text(page("External page"))
        (self.wiki / "linked.md").symlink_to(other / "page.md")
        self.assertNotIn("External page", self.run_script()[1])
        (self.wiki / "linked.md").unlink()
        self.wiki.rmdir()
        self.wiki.symlink_to(other)
        self.assertNotIn("External page", self.run_script()[1])

    def test_llm_wiki_link_loop_is_reported(self):
        self.wiki.rmdir()
        os.symlink("llm-wiki", self.wiki)
        code, out = self.run_script()
        self.assertEqual(code, 0)
        self.assertIn("cannot read", out)
        self.assertEqual(self.run_main("--check")[0], 1)

    @unittest.skipIf(os.geteuid() == 0, "root can read anything")
    def test_inaccessible_link_target_is_reported_not_a_traceback(self):
        locked = Path(self._tmp.name) / "locked"
        (locked / "wiki").mkdir(parents=True)
        self.wiki.rmdir()
        os.symlink(locked / "wiki", self.wiki)
        locked.chmod(0)
        try:
            code, out = self.run_script()
            check, _ = self.run_main("--check")
        finally:
            locked.chmod(0o755)
        self.assertEqual(code, 0)
        self.assertIn("cannot read", out)
        self.assertEqual(check, 1)

    def test_check_lists_every_problem(self):
        for i in range(300):
            self.write(f"bad{i:03}.md", "# no header\n")
        code, out = self.run_main("--check")
        self.assertEqual(code, 1)
        self.assertEqual(out.count("! "), 300)
        self.assertNotIn("more problems", out)

    def test_category_list_is_a_problem(self):
        self.write("a.md", page("A page", extra=["category:", "  - x"]))
        _, out = self.run_main()
        self.assertIn("! a.md: category must be one value", out)

if __name__ == "__main__":
    unittest.main()
