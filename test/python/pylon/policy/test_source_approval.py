import importlib.machinery
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest import mock

from pylon.policy import skills, source_approval

A, B, C, D = (char * 40 for char in "abcd")
ZERO = "0" * 40
REMOTE = "https://github.com/human/policies.git"


def event(before, after, *, identity=1, login="human", kind="pr_merge", actor_type="User"):
    return {"id": identity, "ref": "refs/heads/main", "before": before, "after": after,
            "activity_type": kind, "actor": {"login": login, "type": actor_type}}


class ApprovalTest(unittest.TestCase):
    def test_consecutive_human_merges_and_multi_commit_push(self):
        # One push may cover several commits. Its before/after, rather than
        # author/committer data from each commit, is the approval evidence.
        source_approval.verify([event(B, D, identity=2), event(A, B)], A, D, "HUMAN")

    def test_every_actor_in_the_range_is_checked(self):
        for login, actor_type in [("human", "Bot"), ("other", "User"),
                                  ("app[bot]", "Bot")]:
            with self.subTest(login=login, actor_type=actor_type):
                activities = [event(B, C, identity=2),
                              event(A, B, login=login, actor_type=actor_type)]
                with self.assertRaisesRegex(source_approval.Error, "other than"):
                    source_approval.verify(activities, A, C, "human")

    def test_never_skips_a_bad_event_to_find_an_older_trusted_route(self):
        activities = [event(A, B, identity=2, login="bot", actor_type="Bot"), event(A, B)]
        with self.assertRaises(source_approval.Error):
            source_approval.verify(activities, A, B, "human")

    def test_newer_activity_and_older_unrelated_actors_do_not_change_fixed_candidate(self):
        source_approval.verify([event(B, C, identity=3, login="bot", actor_type="Bot"),
                                event(A, B, identity=2), event(ZERO, A, login="other")],
                               A, B, "human")

    def test_missing_target_missing_baseline_and_gaps_are_rejected(self):
        for activities in [[], [event(A, B)], [event(B, C, identity=2)],
                           [event(B, C, identity=2), event(A, D)]]:
            with self.subTest(activities=activities):
                with self.assertRaises(source_approval.Error):
                    source_approval.verify(activities, A, C, "human")

    def test_force_push_does_not_hide_a_bot_push(self):
        activities = [event(C, D, identity=3), event(B, C, identity=2, kind="force_push"),
                      event(A, B, login="bot", actor_type="Bot", kind="push")]
        with self.assertRaisesRegex(source_approval.Error, "other than"):
            source_approval.verify(activities, A, D, "human")

    def test_branch_deletion_and_recreation_are_included(self):
        activities = [event(ZERO, C, identity=3, kind="branch_creation"),
                      event(B, ZERO, identity=2, kind="branch_deletion"), event(A, B)]
        source_approval.verify(activities, A, C, "human")
        activities[1]["actor"]["login"] = "other"
        with self.assertRaises(source_approval.Error):
            source_approval.verify(activities, A, C, "human")

    def test_bootstrap_must_reach_branch_creation(self):
        activities = [event(A, B, identity=2), event(ZERO, A, kind="branch_creation")]
        source_approval.verify(activities, ZERO, B, "human")
        with self.assertRaises(source_approval.Error):
            source_approval.verify(activities[:1], ZERO, B, "human")

    def test_malformed_records_and_unknown_types_are_rejected(self):
        bad = [None, {}, event(A, B, kind="unknown"), event(A, B, kind=[]),
               event(A, B, kind={}), event(A, B, identity="1")]
        for key, value in [("actor", None), ("actor", {"login": None, "type": "User"}),
                           ("ref", "refs/heads/other"), ("before", "wrong"),
                           ("after", "wrong"), ("before", "a" * 64)]:
            bad.append({**event(A, B), key: value})
        for activity in bad:
            with self.subTest(activity=activity):
                with self.assertRaises(source_approval.Error):
                    source_approval.verify([activity], A, B, "human")

    def test_repeated_activity_cannot_bridge_a_gap(self):
        with self.assertRaisesRegex(source_approval.Error, "repeated"):
            source_approval.verify([event(B, C), event(A, B)], A, C, "human")

    def test_invalid_candidate_is_rejected_even_on_no_change(self):
        for before, after in [("x", "x"), (A, ZERO), (None, B), (A, "b" * 64)]:
            with self.subTest(before=before, after=after):
                with self.assertRaises(source_approval.Error):
                    source_approval.verify([], before, after, "human")


class AnonymousApiTest(unittest.TestCase):
    def setUp(self):
        self.opener = self.enterContext(mock.patch.object(source_approval, "build_opener"))

    def page(self, events, link=""):
        response = mock.MagicMock()
        response.__enter__.return_value = response
        response.read.return_value = json.dumps(events).encode()
        response.headers = {"Link": link}
        return response

    def test_anonymous_approval_follows_next_without_gh_or_authorization(self):
        source_approval.check(REMOTE, A, A, anonymous=True)
        self.opener.assert_not_called()
        url = "https://api.github.com/repos/human/policies/activity?after=cursor"
        get = self.opener.return_value.open
        get.side_effect = [self.page([event(B, C, identity=2)], f'<{url}>; rel="next"'),
                           self.page([event(A, B)])]
        source_approval.check(REMOTE, A, C, anonymous=True)
        self.assertIsInstance(self.opener.call_args.args[0], source_approval.NoRedirect)
        first, second = get.call_args_list
        self.assertEqual(first.args[0].full_url, "https://api.github.com/repos/human/policies/activity"
                         "?ref=refs%2Fheads%2Fmain&direction=desc&per_page=100")
        self.assertEqual(second.args[0].full_url, url)
        for call in (first, second):
            headers = {k.lower(): v for k, v in call.args[0].header_items()}
            self.assertNotIn("authorization", headers)
            self.assertEqual(headers["accept"], "application/vnd.github+json")
            self.assertEqual(headers["x-github-api-version"], "2022-11-28")
            self.assertEqual(headers["user-agent"], "pylon")
            self.assertLessEqual(call.kwargs["timeout"], 60)

    def test_anonymous_rejects_other_actor_and_untrusted_next(self):
        get = self.opener.return_value.open
        get.return_value = self.page([event(A, B, login="other")])
        with self.assertRaisesRegex(source_approval.Error, "other than"):
            source_approval.check(REMOTE, A, B, anonymous=True)
        for url in ("https://api.github.com.example.org/", "http://api.github.com/",
                    "https://api.github.com/a b", "https://api.github.com/\n"):
            get.reset_mock()
            get.return_value = self.page([], f'<{url}>; rel="next"')
            with self.assertRaisesRegex(source_approval.Error, "next link"):
                source_approval.check(REMOTE, A, B, anonymous=True)
            self.assertEqual(get.call_count, 1)

    def test_anonymous_limits_and_redaction(self):
        get = self.opener.return_value.open
        get.return_value = self.page([], '<https://api.github.com/next>; rel="next"')
        with mock.patch.object(source_approval, "MAX_PAGES", 2), self.assertRaisesRegex(
                source_approval.Error, "too many"):
            source_approval.check(REMOTE, A, B, anonymous=True)
        self.assertEqual(get.call_count, 2)
        with mock.patch.object(source_approval.time, "monotonic", side_effect=[0, 1, 61]), \
                self.assertRaisesRegex(source_approval.Error, "timed out"):
            source_approval.check(REMOTE, A, B, anonymous=True)
        get.return_value.read.return_value = b"upstream-body"
        with mock.patch.object(source_approval, "MAX_PAGE_BYTES", 5), self.assertRaisesRegex(
                source_approval.Error, "too large"):
            source_approval.check(REMOTE, A, B, anonymous=True)
        with self.assertRaises(source_approval.Error) as caught:
            source_approval.check(REMOTE, A, B, anonymous=True)
        self.assertNotIn("upstream-body", str(caught.exception))


class ApiTest(unittest.TestCase):
    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_cursor_pages_are_read_without_approval_hiding_filters(self, run):
        run.return_value = subprocess.CompletedProcess([], 0, json.dumps(
            [[event(B, C, identity=2)], [event(A, B)]]), "")
        source_approval.check(REMOTE, A, C)
        command = run.call_args.args[0]
        self.assertIn("--paginate", command)
        self.assertIn("--slurp", command)
        self.assertIn("--hostname", command)
        self.assertIn("github.com", command)
        self.assertEqual(command[-1], "repos/human/policies/activity"
                         "?ref=refs%2Fheads%2Fmain&direction=desc&per_page=100")

    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_second_page_bot_is_rejected(self, run):
        run.return_value = subprocess.CompletedProcess([], 0, json.dumps(
            [[event(B, C, identity=2)], [event(A, B, login="bot", actor_type="Bot")]]), "")
        with self.assertRaises(source_approval.Error):
            source_approval.check(REMOTE, A, C)

    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_no_change_needs_no_api(self, run):
        source_approval.check(REMOTE, A, A)
        run.assert_not_called()

    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_non_text_activity_response_is_an_error(self, run):
        marker = "synthetic-sensitive-output"
        run.side_effect = UnicodeDecodeError("utf-8", marker.encode(), 0, 1, "invalid")
        with self.assertRaises(source_approval.Error) as caught:
            source_approval.check(REMOTE, A, B)
        self.assertNotIn(marker, str(caught.exception))

    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_api_failures_never_include_the_response_or_credentials(self, run):
        marker = "synthetic-private-response"
        failures = [subprocess.CompletedProcess([], 1, marker, marker),
                    subprocess.CompletedProcess([], 0, marker, ""),
                    subprocess.CompletedProcess([], 0, '{"error": "private"}', ""),
                    subprocess.CompletedProcess([], 0, '[{}]', "")]
        for result in failures:
            run.return_value = result
            with self.subTest(result=result):
                with self.assertRaises(source_approval.Error) as caught:
                    source_approval.check(REMOTE, A, B)
                self.assertNotIn(marker, str(caught.exception))
        for failure in [FileNotFoundError(marker), subprocess.TimeoutExpired([marker], 60)]:
            run.side_effect = failure
            with self.assertRaises(source_approval.Error) as caught:
                source_approval.check(REMOTE, A, B)
            self.assertNotIn(marker, str(caught.exception))

    @mock.patch("pylon.policy.source_approval.subprocess.run")
    def test_only_configured_github_https_shape_is_supported(self, run):
        for remote in ["https://other.example/human/policies.git", "/local/repo",
                       "https://github.com/human/policies.git?token=secret"]:
            with self.assertRaises(source_approval.Error):
                source_approval.check(remote, A, B)
        run.assert_not_called()


class CheckoutApprovalTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.remote = self.tmp / "remote"
        self.remote.mkdir()
        self.git(self.remote, "init", "-q", "-b", "main")
        self.git(self.remote, "config", "user.name", "synthetic human")
        self.git(self.remote, "config", "user.email", "human@example.invalid")
        self.checkout = self.tmp / "installed/policy"
        self.file = "skills/example/SKILL.md"
        self.base = self.commit("approved initial skill\n")
        self.activities = [event(ZERO, self.base, kind="branch_creation")]
        self.update()

    def git(self, checkout, *args):
        return skills.git(checkout, *args)

    def commit(self, text):
        path = self.remote / self.file
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        self.git(self.remote, "add", "-A")
        self.git(self.remote, "commit", "-qm", "synthetic source change")
        return self.git(self.remote, "rev-parse", "HEAD")

    def approve(self, remote, before, after):
        source_approval.verify(self.activities, before, after, "human")

    def update(self):
        skills.update_checkout(self.checkout, str(self.remote), approve=self.approve)

    def advance(self, **kwargs):
        candidate = self.commit("candidate skill\n")
        self.activities.insert(0, event(self.base, candidate, identity=2, **kwargs))
        return candidate

    def assert_old(self):
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), self.base)
        self.assertEqual((self.checkout / self.file).read_text(), "approved initial skill\n")

    def test_approved_candidate_is_installed(self):
        candidate = self.advance()
        self.update()
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), candidate)
        self.assertEqual((self.checkout / self.file).read_text(), "candidate skill\n")

    def test_rejected_candidate_leaves_installed_skill_and_links_unchanged(self):
        self.advance(login="bot", actor_type="Bot")
        tools = [self.tmp / "tool/skills"]
        skills.link_skills([self.checkout], tools)
        with self.assertRaises(skills.Error):
            self.update()
        self.assert_old()
        self.assertEqual((tools[0] / "example/SKILL.md").read_text(), "approved initial skill\n")

    def test_missing_history_and_api_failure_leave_installed_files(self):
        self.advance()
        self.activities = []
        with self.assertRaises(skills.Error):
            self.update()
        self.assert_old()
        with self.assertRaises(skills.Error):
            skills.update_checkout(self.checkout, str(self.remote),
                                   approve=mock.Mock(side_effect=source_approval.Error("API unavailable")))
        self.assert_old()

    def test_first_clone_is_not_published_or_left_behind_on_failure(self):
        for approve in [mock.Mock(side_effect=source_approval.Error("history missing")),
                        mock.Mock(side_effect=source_approval.Error("bot push"))]:
            new = self.tmp / "new/policy"
            with self.assertRaises(skills.Error):
                skills.update_checkout(new, str(self.remote), approve=approve)
            self.assertFalse(new.exists())
            self.assertEqual([p.name for p in new.parent.iterdir()], [".policy.update.lock"])

    def test_invalid_box_tree_is_rejected_even_with_human_approval(self):
        boxes = self.remote / "boxes"
        boxes.mkdir()
        (boxes / "example.toml").write_text('[github]\nrepositories = ["human/example"]\n')
        self.advance()
        with self.assertRaisesRegex(skills.Error, "version"):
            self.update()
        self.assert_old()
        # A new clone has the same restriction, before it is made visible.
        new = self.tmp / "new/policy"
        with self.assertRaisesRegex(skills.Error, "version"):
            skills.update_checkout(new, str(self.remote), approve=self.approve)
        self.assertFalse(new.exists())

    def test_valid_box_policy_is_accepted_on_update_and_first_clone(self):
        boxes = self.remote / "boxes"
        boxes.mkdir()
        (boxes / "example.toml").write_text(
            'version = 1\n[github]\nrepositories = ["human/example"]\n')
        candidate = self.advance()
        self.update()
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), candidate)
        new = self.tmp / "new/policy"
        skills.update_checkout(new, str(self.remote), approve=self.approve)
        self.assertEqual(self.git(new, "rev-parse", "HEAD"), candidate)

    def test_bad_policy_keeps_existing_preferences_links_and_hooks(self):
        (self.remote / "preferences.md").write_text("old preferences")
        self.commit("approved initial skill\n")
        skills.update_checkout(self.checkout, str(self.remote), approve=lambda *args: None)
        before = self.git(self.checkout, "rev-parse", "HEAD")
        boxes = self.remote / "boxes"
        boxes.mkdir()
        (boxes / "example.toml").write_text("version = true\n")
        self.commit("candidate skill\n")
        tools = [self.tmp / "tool/skills"]
        preferences = [self.tmp / "tool/preferences"]
        settings = self.tmp / "tool/settings.json"
        skills.link_skills([self.checkout], tools)
        skills.link_preferences(self.checkout, preferences)
        settings.write_text('{"hooks": {"SessionStart": []}}\n')
        old_settings = settings.read_bytes()
        with self.assertRaises(skills.Error):
            skills.update_checkout(self.checkout, str(self.remote), approve=lambda *args: None)
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), before)
        self.assertEqual((tools[0] / "example/SKILL.md").read_text(), "approved initial skill\n")
        self.assertEqual(preferences[0].read_text(), "old preferences")
        self.assertEqual(settings.read_bytes(), old_settings)

    def test_origin_mismatch_does_not_even_fetch(self):
        candidate = self.advance()
        self.git(self.checkout, "remote", "set-url", "origin", str(self.tmp / "other"))
        with self.assertRaisesRegex(skills.Error, "origin differs"):
            self.update()
        self.assert_old()
        self.assertNotEqual(self.git(self.checkout, "rev-parse", "refs/remotes/origin/main"), candidate)

    def test_ignored_local_file_is_not_overwritten(self):
        (self.checkout / ".git/info/exclude").write_text("local.conf\n")
        (self.checkout / "local.conf").write_text("keep\n")
        (self.remote / "local.conf").write_text("upstream\n")
        self.git(self.remote, "add", "-f", "local.conf")
        self.git(self.remote, "commit", "-qm", "synthetic ignored path")
        with self.assertRaisesRegex(skills.Error, "local changes"):
            skills.update_checkout(self.checkout, str(self.remote), approve=lambda *args: None)
        self.assert_old()
        self.assertEqual((self.checkout / "local.conf").read_text(), "keep\n")

    def test_ref_lock_failure_keeps_checkout_clean(self):
        candidate = self.advance()
        lock = self.checkout / ".git/refs/heads/main.lock"
        lock.write_text("locked")
        with self.assertRaisesRegex(skills.Error, "kept the current checkout"):
            self.update()
        self.assert_old()
        lock.unlink()
        self.update()
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), candidate)
        self.assertEqual((self.checkout / self.file).read_text(), "candidate skill\n")

    def test_non_fast_forward_is_never_reset_even_if_human_approved(self):
        self.git(self.remote, "checkout", "--orphan", "rewritten")
        self.git(self.remote, "rm", "-rf", ".")
        candidate = self.commit("rewritten source\n")
        self.git(self.remote, "branch", "-f", "main", candidate)
        self.activities.insert(0, event(self.base, candidate, identity=2, kind="force_push"))
        with self.assertRaises(skills.Error):
            self.update()
        self.assert_old()

    def test_worktree_changed_during_approval_is_not_overwritten(self):
        self.advance()
        def change_worktree(*args):
            self.approve(*args)
            (self.checkout / self.file).write_text("local edit\n")
        with self.assertRaisesRegex(skills.Error, "local changes"):
            skills.update_checkout(self.checkout, str(self.remote), approve=change_worktree)
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), self.base)
        self.assertEqual((self.checkout / self.file).read_text(), "local edit\n")

    def test_fetch_moving_after_approval_cannot_change_the_applied_commit(self):
        candidate = self.advance()
        def move_tracking_ref(*args):
            self.approve(*args)
            self.commit("later, unchecked change\n")
            self.git(self.checkout, "fetch", "origin", "+refs/heads/main:refs/remotes/origin/main")
        skills.update_checkout(self.checkout, str(self.remote), approve=move_tracking_ref)
        self.assertEqual(self.git(self.checkout, "rev-parse", "HEAD"), candidate)
        self.assertEqual((self.checkout / self.file).read_text(), "candidate skill\n")


class CommandTest(unittest.TestCase):
    def test_help_and_invalid_arguments_do_not_modify_home(self):
        path = Path(__file__).resolve().parents[4] / "bin/pylon"
        cases = [(["--help"], 0), (["skills", "--help"], 0),
                 (["box-policy", "--help"], 0), ([], 2), (["unknown"], 2),
                 (["skills"], 2), (["skills", "unknown"], 2),
                 (["box-policy", "check"], 2), (["box-policy", "unknown", "/tmp"], 2)]
        with tempfile.TemporaryDirectory() as directory:
            for arguments, expected in cases:
                with self.subTest(arguments=arguments):
                    result = subprocess.run([str(path), *arguments], capture_output=True, text=True,
                                            env={**os.environ, "HOME": directory})
                    self.assertEqual(result.returncode, expected, result.stderr)
                    self.assertEqual(list(Path(directory).iterdir()), [])

    def test_skills_status_uses_the_isolated_home_without_writing(self):
        path = Path(__file__).resolve().parents[4] / "bin/pylon"
        with tempfile.TemporaryDirectory() as directory:
            result = subprocess.run([str(path), "skills", "status"], capture_output=True, text=True,
                                    env={**os.environ, "HOME": directory})
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn(str(Path(directory) / ".agents/skills"), result.stdout)
            self.assertIn(str(Path(directory) / ".qoder/skills"), result.stdout)
            self.assertIn(f"{Path(directory) / '.config/opencode/AGENTS.md'}: (none)",
                          result.stdout)
            self.assertIn(f"{Path(directory) / '.gemini/AGENTS.md'}: (none)",
                          result.stdout)
            self.assertIn(f"{Path(directory) / '.qoder/AGENTS.md'}: (none)",
                          result.stdout)
            self.assertEqual(list(Path(directory).iterdir()), [])

    def test_status_and_remove_after_switch_to_zero_sources(self):
        path = Path(__file__).resolve().parents[4] / "bin/pylon"
        home = Path(self.enterContext(tempfile.TemporaryDirectory()))
        host = home / ".config/pylon/host.toml"
        host.parent.mkdir(parents=True)
        old = home / ".local/share/agent-policies/retired"
        skill = home / ".agents/skills/old"
        skill.parent.mkdir(parents=True)
        skill.symlink_to(os.path.relpath(old / "skills/old", skill.parent))
        pref = home / ".codex/AGENTS.md"
        pref.parent.mkdir()
        pref.symlink_to(old / "preferences.md")
        local = home / ".agents/skills/local"
        local.mkdir()

        def run(command):
            return subprocess.run([str(path), "skills", command], capture_output=True, text=True,
                                  check=True, env={**os.environ, "HOME": str(home),
                                                   "XDG_CONFIG_HOME": str(home / ".config")}).stdout

        host.write_text(f'[policy.sources.extra]\nrole = "skills"\nremote = "{REMOTE}"\n')
        self.assertIn("agent-policies/extra: missing", run("status"))
        host.write_text("[policy]\nsources = {}\n")
        status = run("status")
        self.assertNotIn("agent-policies/", status)
        self.assertIn(f"{pref}: linked", status)
        self.assertIn(f"{skill.parent}: old", status)
        run("remove")
        self.assertFalse(skill.is_symlink())
        self.assertFalse(pref.is_symlink())
        self.assertTrue(local.is_dir())

    def test_broken_config_does_not_prevent_removal_or_disclose_values(self):
        path = Path(__file__).resolve().parents[4] / "bin/pylon"
        home = Path(self.enterContext(tempfile.TemporaryDirectory()))
        host = home / ".config/pylon/host.toml"
        host.parent.mkdir(parents=True)
        old = home / ".local/share/agent-policies/retired"
        skill = home / ".agents/skills/old"
        pref = home / ".codex/AGENTS.md"
        settings = home / ".claude/settings.json"
        for entry in (skill, pref, settings):
            entry.parent.mkdir(parents=True)
        skill.symlink_to(old / "skills/old")
        pref.symlink_to(old / "preferences.md")
        settings.write_text(json.dumps({"hooks": {"SessionStart": [{"hooks": [
            {"command": "~/.agents/skills/old/start"}, {"command": "echo local"},
        ]}]}}))

        def run(command, config, message):
            host.write_text(config)
            result = subprocess.run([str(path), "skills", command], capture_output=True, text=True,
                                    env={**os.environ, "HOME": str(home),
                                         "XDG_CONFIG_HOME": str(home / ".config")})
            self.assertEqual(result.returncode, 1)
            self.assertIn(message, result.stderr)
            self.assertNotIn("bad-value", result.stderr)
            return result.stdout

        for section in ("policy", "github_app"):
            status = run("status", f'{section} = "bad-value"', f"invalid pylon host.toml: [{section}]")
            self.assertIn(f"{pref}: linked", status)
        status = run("remove", "[bad-value", "cannot read pylon host.toml")
        self.assertIn(f"{skill.parent}: (none)", status)
        self.assertIn(f"{pref}: (none)", status)
        self.assertIn(f"{settings}: hooks (none)", status)
        self.assertFalse(skill.is_symlink())
        self.assertFalse(pref.is_symlink())
        self.assertEqual(json.loads(settings.read_text())["hooks"]["SessionStart"][0]["hooks"],
                         [{"command": "echo local"}])

    def test_update_error_exits_before_installing_any_links_or_hooks(self):
        path = Path(__file__).resolve().parents[4] / "bin/pylon"
        loader = importlib.machinery.SourceFileLoader("pylon_cli", str(path))
        spec = importlib.util.spec_from_loader(loader.name, loader)
        command = importlib.util.module_from_spec(spec)
        loader.exec_module(command)
        with mock.patch("sys.argv", [str(path), "skills", "update"]), \
                mock.patch.object(skills, "update_sources", side_effect=skills.Error("approval failed")), \
                mock.patch.object(skills, "link_skills") as links, \
                mock.patch.object(skills, "link_preferences") as preferences, \
                mock.patch.object(skills, "sync_hooks") as hooks, \
                mock.patch.object(command.box, "sync_policy") as sync_policy, \
                mock.patch("sys.stderr"):
            self.assertEqual(command.main(), 1)
        links.assert_not_called()
        preferences.assert_not_called()
        hooks.assert_not_called()
        sync_policy.assert_not_called()


if __name__ == "__main__":
    unittest.main()
