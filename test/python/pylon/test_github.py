"""Model the GitHub endpoints used by the owner. Never use a real login here."""

import base64
from contextlib import redirect_stderr, redirect_stdout
from copy import deepcopy
from io import StringIO
import json
from pathlib import Path
import runpy
import subprocess
import sys
import unittest
from unittest.mock import patch

from pylon import github


class ProtectionTest(unittest.TestCase):
    def setUp(self):
        self.owner = {"login": "human", "id": 17, "type": "User"}
        self.info = {"owner": self.owner, "full_name": "human/demo", "visibility": "public",
                     "permissions": {"admin": True}, "archived": False,
                     "allow_auto_merge": True, "default_branch": "current", "fork": False}
        self.who = self.owner
        self.rules = {}
        self.pulls = [{"user": {"id": 91}}]
        self.content = b"* @human\n"
        self.mode = "100644"
        self.empty = False
        self.omit_update_parameters = False
        self.writes = []
        fake = patch.object(github, "api", side_effect=self.response)
        fake.start()
        self.addCleanup(fake.stop)

    def response(self, path, method="GET", body=None, *, pages=False):
        if method != "GET":
            self.writes.append((method, path, body))
        if path == "user":
            return self.who
        base = "repos/human/demo"
        self.assertTrue(path.startswith(base))
        suffix = path[len(base):]
        if suffix == "":
            if method == "PATCH":
                self.assertEqual(body, {"allow_auto_merge": False})
                self.info.update(body)
            return deepcopy(self.info)
        if suffix == "/rulesets" and method == "POST":
            index = len(self.rules) + 1
            self.rules[index] = {**deepcopy(body), "id": index}
            if self.omit_update_parameters:
                for rule in self.rules[index]["rules"]:
                    if rule["type"] == "update":
                        del rule["parameters"]
            return {"id": index}
        if suffix == "/rulesets?per_page=100":
            self.assertTrue(pages)
            return list(self.rules.values())
        if suffix.startswith("/rulesets/"):
            return self.rules[int(suffix.split("/")[-1])]
        if suffix == "/branches/current":
            if self.empty:
                raise github.Error("default branch missing")
            return {"commit": {"commit": {"tree": {"sha": "root"}}}}
        if suffix == "/git/trees/root":
            return {"truncated": False, "tree": [
                {"type": "tree", "path": ".github", "mode": "040000", "sha": "dir"}]}
        if suffix == "/git/trees/dir":
            entry = {"type": "blob", "path": "CODEOWNERS", "mode": self.mode, "sha": "file"}
            return {"truncated": False, "tree": [entry] if self.content is not None else []}
        if suffix == "/git/blobs/file":
            return {"encoding": "base64", "content": base64.b64encode(self.content).decode()}
        if suffix == "/pulls?state=open&base=current&per_page=100":
            self.assertTrue(pages)
            return self.pulls
        self.fail((method, path))

    def test_protect_and_repeat(self):
        full_name = "human/demo"
        self.assertEqual(github.check(full_name, apply=True), [])
        self.assertEqual([verb for verb, _, _ in self.writes], ["PATCH", "POST", "POST"])
        update, review = self.rules.values()
        self.assertEqual(update["conditions"]["ref_name"], {"include": ["~DEFAULT_BRANCH"], "exclude": []})
        self.assertEqual(update["bypass_actors"], [
            {"actor_id": 17, "actor_type": "User", "bypass_mode": "pull_request"}])
        self.assertEqual({r["type"] for r in update["rules"]}, {"update", "deletion", "non_fast_forward"})
        self.assertEqual(review["bypass_actors"], [])
        self.assertEqual(review["rules"][0]["type"], "pull_request")
        options = review["rules"][0]["parameters"]
        self.assertTrue(options["require_code_owner_review"])
        self.assertTrue(options["dismiss_stale_reviews_on_push"])
        self.assertFalse(options["require_last_push_approval"])
        self.assertEqual(options["required_approving_review_count"], 1)
        self.writes.clear()
        self.assertEqual(github.check(full_name, apply=True), [])
        self.assertEqual(self.writes, [])

    def test_bare_update_on_non_fork_after_creation_and_on_retry(self):
        self.omit_update_parameters = True
        self.content = None
        self.assertIn("CODEOWNERS", str(github.check("human/demo", apply=True)))
        self.assertEqual(self.rules[1]["rules"][0], {"type": "update"})
        self.content = b"* @human"
        self.writes.clear()
        self.assertEqual(github.check("human/demo"), ["missing pylon-owner-review"])
        self.assertEqual(self.writes, [])
        self.assertEqual(github.check("human/demo", apply=True), [])
        self.assertEqual([body["name"] for _, _, body in self.writes], ["pylon-owner-review"])
        self.assertEqual(github.check("human/demo"), [])

    def test_fork_with_explicitly_disabled_upstream_sync(self):
        self.info["fork"] = True
        self.assertEqual(github.check("human/demo", apply=True), [])
        self.assertEqual(github.check("human/demo"), [])

    def test_ambiguous_or_enabled_upstream_sync_never_passes(self):
        self.omit_update_parameters = True
        self.info["fork"] = True
        with self.assertRaisesRegex(github.Error, "pylon-owner-merge.*update"):
            github.check("human/demo", apply=True)
        self.assertEqual(list(self.rules), [1])
        self.writes.clear()
        del self.info["fork"]
        with self.assertRaisesRegex(github.Error, "update"):
            github.check("human/demo", apply=True)
        self.info["fork"] = False
        for params in ({}, None, {"update_allows_fetch_and_merge": True}):
            self.rules[1]["rules"][0]["parameters"] = params
            for apply in (False, True):
                with self.assertRaisesRegex(github.Error, "update"):
                    github.check("human/demo", apply=apply)
        self.assertEqual(self.writes, [])

    def test_missing_file_and_self_authored_pr_delay_review_only(self):
        self.content = None
        self.pulls.append({"user": self.owner, "html_url": "PR-42"})
        problems = github.check("human/demo", apply=True)
        self.assertIn("PR-42", str(problems))
        self.assertIn("CODEOWNERS", str(problems))
        self.assertFalse(self.info["allow_auto_merge"])
        self.assertEqual(list(self.rules), [1])
        self.content = b"* @human"
        self.assertTrue(github.check("human/demo", apply=True))
        self.assertEqual(list(self.rules), [1])
        self.pulls.pop()
        self.assertFalse(github.check("human/demo", apply=True))
        self.writes.clear()
        self.pulls.append({"user": self.owner, "html_url": "PR-43"})
        self.assertTrue(github.check("human/demo", apply=True))
        self.assertEqual(self.writes, [])

    def test_codeowners_must_be_regular_file_without_exceptions(self):
        for content, mode in [(b"* @human\n/script @bot\n", "100644"), (b"* @human", "120000")]:
            self.content, self.mode = content, mode
            self.assertTrue(github.check("human/demo", apply=True))
            self.assertEqual(list(self.rules), [1])

    def test_github_login_case_does_not_change_the_owner(self):
        self.content = b"* @Human\n"
        self.assertFalse(github.check("human/demo", apply=True))

    def test_empty_repository_stops_before_writing(self):
        self.empty = True
        with self.assertRaisesRegex(github.Error, "default branch"):
            github.check("human/demo", apply=True)
        self.assertEqual(self.writes, [])

    def test_conflicting_or_duplicate_rule_blocks_verification_and_all_writes(self):
        github.check("human/demo", apply=True)
        self.writes.clear()
        self.info["allow_auto_merge"] = True
        rules = self.rules[2]["rules"]
        for extra in ({"type": "update"}, deepcopy(rules[0])):
            rules.append(extra)
            for apply in (False, True):
                with self.assertRaisesRegex(github.Error, "pylon-owner-review"):
                    github.check("human/demo", apply=apply)
            self.assertEqual(self.writes, [])
            rules.pop()

    def test_drift_and_hidden_bypass_do_not_pass_or_get_overwritten(self):
        github.check("human/demo", apply=True)
        self.writes.clear()
        original = deepcopy(self.rules)
        for key, value in [("enforcement", "disabled"), ("conditions", {}), ("rules", []),
                           ("bypass_actors", [{"actor_type": "Integration"}])]:
            self.rules = deepcopy(original)
            self.rules[2][key] = value
            with self.assertRaises(github.Error):
                github.check("human/demo", apply=True)
        del self.rules[2]["bypass_actors"]
        with self.assertRaises(github.Error):
            github.check("human/demo")
        self.assertEqual(self.writes, [])

    def test_verify_missing_auto_merge_and_preserve_other_rules(self):
        self.rules[1] = {"id": 1, "name": "unrelated"}
        del self.info["allow_auto_merge"]
        self.assertIn("auto-merge", str(github.check("human/demo")))
        with self.assertRaises(github.Error):
            github.check("human/demo", apply=True)
        self.assertEqual(self.writes, [])
        self.info["allow_auto_merge"] = False
        self.assertFalse(github.check("human/demo", apply=True))
        self.assertEqual(self.rules[1], {"id": 1, "name": "unrelated"})

    def test_no_writes_for_wrong_identity_repository_or_visibility(self):
        for change in ({"visibility": "private"}, {"archived": True},
                       {"permissions": {"admin": False}}, {"full_name": "human/other"},
                       {"owner": {"type": "Organization"}}):
            with patch.dict(self.info, change), self.assertRaises(github.Error):
                github.check("human/demo", apply=True)
        self.who = {"type": "User", "id": 18}
        with self.assertRaises(github.Error):
            github.check("human/demo", apply=True)
        for name in ("bad/name", "..", "a?b"):
            with self.assertRaises(github.Error):
                github.check(f"human/{name}", apply=True)
        self.assertEqual(self.writes, [])

    def test_cli_verify_never_changes_settings(self):
        cli = Path(__file__).resolve().parents[3] / "bin/pylon"
        main = runpy.run_path(str(cli))["main"]
        command = ["pylon", "github", "protect"]
        with patch.object(sys, "argv", [*command, "human/demo", "--verify"]), redirect_stderr(StringIO()) as err:
            self.assertEqual(main(), 1)
            self.assertIn("INCOMPLETE", err.getvalue())
        self.assertEqual(self.writes, [])
        with patch.object(sys, "argv", [*command, "human/demo"]), redirect_stdout(StringIO()):
            self.assertEqual(main(), 0)
        self.assertEqual(len(self.rules), 2)
        self.writes.clear()
        with patch.object(sys, "argv", [*command, "--verify", "human/demo"]), redirect_stdout(StringIO()) as out:
            self.assertEqual(main(), 0)
            self.assertIn("PASS", out.getvalue())
        self.assertEqual(self.writes, [])


class ClientTest(unittest.TestCase):
    def test_empty_repository_never_calls_github(self):
        cli = Path(__file__).resolve().parents[3] / "bin/pylon"
        main = runpy.run_path(str(cli))["main"]
        for flags in ([], ["--verify"]):
            with patch.object(sys, "argv", ["pylon", "github", "protect", "", *flags]):
                with patch.object(github, "api") as api, redirect_stderr(StringIO()):
                    self.assertNotEqual(main(), 0)
                api.assert_not_called()

    @patch("subprocess.run")
    def test_paginate_and_pin_host(self, run):
        run.return_value.stdout = json.dumps([[1], [2]])
        self.assertEqual(github.api("repos/human/demo/rulesets", pages=True), [1, 2])
        command = run.call_args.args[0]
        self.assertIn("--paginate", command)
        self.assertIn("--slurp", command)
        self.assertEqual(command[command.index("--hostname") + 1], "github.com")

    @patch("subprocess.run")
    def test_do_not_repeat_or_echo_failed_write(self, run):
        run.side_effect = subprocess.CalledProcessError(1, "gh", stderr="private error")
        with self.assertRaises(github.Error) as caught:
            github.api("repos/human/demo/rulesets", "POST", {"name": "demo"})
        self.assertNotIn("private error", str(caught.exception))
        run.assert_called_once()

    def test_cli_requires_exactly_one_repository(self):
        cli = Path(__file__).resolve().parents[3] / "bin/pylon"
        for args in (["create", "demo", "--public"], ["audit", "human/demo"], ["protect"],
                     ["protect", "--verify"], ["protect", "--public"], ["protect", "human/a", "--ver"],
                     ["protect", "human/a", "human/b"], ["protect", "--verify", "human/a", "human/b"]):
            result = subprocess.run([sys.executable, "-B", cli, "github", *args],
                                    capture_output=True, env={"PATH": "/nonexistent"})
            self.assertEqual(result.returncode, 2, result.stderr)


if __name__ == "__main__":
    unittest.main()
