import os
from pathlib import Path
import subprocess
import tempfile
import traceback
import unittest
from unittest import mock

from pylon.policy import box_policy, skills


class PolicyTest(unittest.TestCase):
    def parse(self, text, path="boxes/task.toml"):
        return box_policy.parse(text.encode(), source="example", path=path)

    def test_empty_development_and_canonical_repositories(self):
        for text in ["version = 1", "version = 1\n[github]",
                     "version = 1\n[github]\nrepositories = []"]:
            self.assertEqual(self.parse(text), box_policy.Policy())
        self.assertEqual(self.parse('version = 1\n[github]\n'
                                    'repositories = ["Example-Owner/Example.Repo"]'),
                         box_policy.Policy(("example-owner/example.repo",)))

    def test_bad_versions_types_and_unknown_fields_are_rejected(self):
        documents = ["", "version = true", "version = 1.0", 'version = "1"', "version = 2",
                     "version = 1\nagent_policy = []", "version = 1\ngithub = []",
                     "version = 1\ngithub = false", "version = 1\n[github]\nunknown = 1",
                     'version = 1\n[github]\nrepositories = "owner/repo"',
                     "version = 1\n[github]\nrepositories = [1]",
                     "version = 1\n[github.repositories]\nrepo = true"]
        for text in documents:
            with self.subTest(text=text), self.assertRaises(box_policy.Error):
                self.parse(text)

    def test_weixin_requires_an_explicit_per_box_boolean(self):
        for fields in ("", "[agent_connect]", "[agent_connect]\nweixin = false\nfeishu = false"):
            policy = self.parse("version = 1\n" + fields)
            self.assertIs(policy.weixin, False)
            self.assertIs(policy.feishu, False)
        self.assertIs(self.parse("version = 1\n[agent_connect]\nfeishu = true").feishu, True)
        for fields in ("agent_connect = true", "agent_connect.other = true",
                       "agent_connect.weixin = 1", 'agent_connect.weixin = "true"',
                       "agent_connect.feishu = 1", 'agent_connect.feishu = "true"'):
            with self.subTest(fields=fields), self.assertRaisesRegex(box_policy.Error, "agent_connect"):
                self.parse("version = 1\n" + fields)

    def test_repositories_reject_urls_paths_wildcards_suffixes_and_duplicates(self):
        for name in ["owner/*", "https://github.com/owner/repo", "/tmp/repo", "owner/",
                     "/repo", "owner/repo.git", "owner/Repo.GIT", "owner/.", "owner/..",
                     "owner/repo/other", "owner/repo name", "../repo"]:
            with self.subTest(name=name), self.assertRaises(box_policy.Error):
                self.parse(f'version = 1\n[github]\nrepositories = ["{name}"]')
            with self.subTest(key=name), self.assertRaisesRegex(box_policy.Error, "github.permissions"):
                self.parse(f'version = 1\n[github.permissions]\n"{name}" = {{ checks = "read" }}')
        with self.assertRaisesRegex(box_policy.Error, "duplicate"):
            self.parse('version = 1\n[github]\nrepositories = ["Owner/Repo", "owner/repo"]')

    def test_github_permissions_are_canonical_and_optional(self):
        self.assertEqual(self.parse("version = 1\n[github.permissions]"), box_policy.Policy())
        policy = self.parse(
            'version = 1\n[github]\nrepositories = ["fixture-owner/two", "Fixture-Owner/One"]\n'
            '[github.permissions]\n"Fixture-Owner/Two" = { statuses = "read", checks = "read" }\n'
            '[github.permissions."fixture-owner/ONE"]\nchecks = "read"'
        )
        self.assertEqual(policy.github_permissions, (
            ("fixture-owner/one", (("checks", "read"),)),
            ("fixture-owner/two", (("checks", "read"), ("statuses", "read"))),
        ))
        self.assertEqual(policy.extra_github_permissions("FIXTURE-owner/Two"),
                         (("checks", "read"), ("statuses", "read")))
        self.assertEqual(policy.extra_github_permissions("fixture-owner/other"), ())

    def test_github_permission_errors_are_redacted(self):
        prefix = '[github.permissions]\n"fixture-owner/one" = '
        cases = [
            ("github.permissions = false", "expected a table"),
            ("[[github.permissions]]", "expected a table"),
            (prefix + '["checks"]', "expected a table"),
            (prefix + '{}', "expected at least one permission"),
            (prefix + '{ checks = "read" }\n"Fixture-Owner/ONE" = { statuses = "read" }',
             "duplicate repository after lowercase conversion"),
        ]
        for perm in ("contents", "pull_requests", "issues", "actions", "workflows",
                     "administration", "metadata", "unlisted-field"):
            cases.append((prefix + f'{{ {perm} = "read" }}', "unsupported permission"))
        for perm in ("checks", "statuses"):
            for level in ('"write"', '"READ"', 'true', '1', '[]', '"unlisted-value"'):
                cases.append((prefix + f'{{ {perm} = {level} }}', f"{perm}: expected 'read'"))
        for document, reason in cases:
            with self.subTest(document=document), self.assertRaises(box_policy.Error) as error:
                self.parse("version = 1\n" + document)
            self.assertIn("boxes/task.toml: github.permissions", str(error.exception))
            self.assertTrue(str(error.exception).endswith(reason))
            for value in ("fixture-owner", "unlisted-field", "unlisted-value"):
                self.assertNotIn(value, str(error.exception).lower())

    def test_github_permissions_require_a_listed_repository(self):
        text = 'version = 1\n[github.permissions]\n"fixture-owner/one" = { checks = "read" }'
        reason = "github.permissions: repository is not in github.repositories"
        with self.assertRaisesRegex(box_policy.Error, "boxes/_default.toml: " + reason):
            self.parse(text, "boxes/_default.toml")
        grant = self.parse(text)
        listed = box_policy.Policy(("fixture-owner/one",))
        with self.assertRaisesRegex(box_policy.Error, "boxes/_default.toml: " + reason):
            box_policy.combine([("source", {"_default": grant, "task": listed})])
        for defaults in ({}, {"_default": box_policy.Policy(("fixture-owner/two",))}):
            with self.subTest(defaults=defaults), self.assertRaisesRegex(
                    box_policy.Error, "source: boxes/task.toml: " + reason):
                box_policy.combine([("source", {**defaults, "task": grant, "other": listed})],
                                   box="other")
        merged = box_policy.combine([("one", {"task": grant}), ("two", {"_default": listed})])
        self.assertEqual(merged["task"].github_permissions, grant.github_permissions)

    def test_combine_rejects_invalid_hand_built_permissions_before_merging(self):
        repo = "fixture-owner/one"
        checks = (("checks", "read"),)
        for permissions in [
            None,
            [(repo, checks)],
            ([repo, checks],),
            ((repo,),),
            ((repo, None),),
            ((repo, list(checks)),),
            ((repo, (("checks",),)),),
            ((repo, (["checks", "read"],)),),
            ((repo, (([], "read"),)),),
            ((repo.upper(), checks),),
            ((repo, checks), (repo, checks)),
            ((repo, checks), (repo, (("statuses", "read"),))),
            ((repo, checks + checks),),
            ((repo, ()),),
            ((repo, (("checks", "write"),)),),
            ((repo, (("issues", "read"),)),),
            ((repo, (("actions", "write"),)),),
            ((repo, (("issues", "write"),)),),
            ((repo, (("unlisted-field", "unlisted-value"),)),),
        ]:
            policy = box_policy.Policy((repo,), github_permissions=permissions)
            for name, others in (("_default", {}), ("task", {}),
                                 ("task", {"_default": box_policy.Policy()})):
                with self.subTest(permissions=permissions, name=name, others=others):
                    with self.assertRaises(box_policy.Error) as error:
                        box_policy.combine([("source", {**others, name: policy})])
                    message = str(error.exception)
                    field = message.removeprefix(f"source: boxes/{name}.toml: ").split(":")[0]
                    self.assertIn(field, ("github.permissions", "github.permissions.checks"))
                    for value in ("fixture-owner", "unlisted-field", "unlisted-value"):
                        self.assertNotIn(value, message.lower())

    def test_github_permissions_merge_by_repository_and_permission(self):
        default = self.parse(
            'version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n'
            '[github.permissions]\n"fixture-owner/one" = { checks = "read" }',
            "boxes/_default.toml",
        )
        task = self.parse('version = 1\n[github.permissions]\n"Fixture-Owner/One" = { statuses = "read" }')
        policies = box_policy.combine([("one", {"_default": default}), ("two", {"task": task})],
                                      box="other")
        self.assertEqual(policies["task"].github_permissions, (
            ("fixture-owner/one", (("checks", "read"), ("statuses", "read"))),
        ))
        self.assertEqual(policies["other"], default)
        duplicate = self.parse('version = 1\n[github.permissions]\n"Fixture-Owner/One" = { checks = "read" }')
        with self.assertRaises(box_policy.Error) as error:
            box_policy.combine([("one", {"_default": default}), ("two", {"task": duplicate})])
        self.assertEqual(str(error.exception), "two: boxes/task.toml: github.permissions: "
                         "permission duplicates boxes/_default.toml from one")

    def test_no_raw_input_values_in_errors(self):
        for data in [b'version = "private-value"', b'version = \xff',
                     b'password = "private-value', b'version = 1\n[github]\n'
                     b'repositories = ["private-value"]',
                     b'version = 1\n[[shared_paths]]\npath = "private-value"\nmode = "rw"']:
            with self.assertRaises(box_policy.Error) as error:
                box_policy.parse(data, source="example", path="boxes/task.toml")
            self.assertIn("example: boxes/task.toml:", str(error.exception))
            self.assertNotIn("private-value", str(error.exception))

    def test_parse_egress_rule_valid_and_invalid(self):
        policy = self.parse(
            'version = 1\n[network]\nallow_egress = ['
            '"192.168.10.8:4000", "192.168.1.5:53/udp", '
            '"[fd00:0000::1]:443/tcp", "[2001:db8::2]:8080/udp"]'
        )
        self.assertEqual(policy.allow_egress, (
            box_policy.EgressRule("192.168.10.8", 4, 4000, "tcp"),
            box_policy.EgressRule("192.168.1.5", 4, 53, "udp"),
            box_policy.EgressRule("fd00::1", 6, 443, "tcp"),
            box_policy.EgressRule("2001:db8::2", 6, 8080, "udp"),
        ))
        self.assertEqual([rule.format_spec() for rule in policy.allow_egress], [
            "192.168.10.8:4000", "192.168.1.5:53/udp",
            "[fd00::1]:443", "[2001:db8::2]:8080/udp",
        ])

        invalid_entries = [
            "",
            " 192.168.10.8:4000",
            "relay.local:4000",
            "192.168.10.0/24:4000",
            "127.0.0.1:8080",
            "[::1]:8080",
            "0.0.0.0:80",
            "[::]:80",
            "224.0.0.1:5353/udp",
            "255.255.255.255:67/udp",
            "[::ffff:192.168.10.8]:4000",
            "[fe80::1%eth0]:4000",
            "192.168.10.8:0",
            "192.168.10.8:65536",
            "192.168.10.8:080",
            "192.168.10.8:²",
            "192.168.10.8:８０",
            "192.168.10.8:4000/icmp",
            "192.168.10.8:4000/TCP",
            "fd00::1:4000",
            "[192.168.10.8]:4000",
            12345,
        ]
        for bad in invalid_entries:
            with self.subTest(bad=bad):
                with self.assertRaises(box_policy.Error) as error:
                    self.parse(f"version = 1\n[network]\nallow_egress = [{bad!r}]")
                self.assertIn("example: boxes/task.toml: network.allow_egress[0]:", str(error.exception))

    def test_network_types_unknown_fields_and_redacted_errors(self):
        for document, field in [
            ("allow_egress = []", "document"),
            ("network = false", "network"),
            ("[[network]]", "network"),
            ('[network]\nprivate-value = true', "network"),
            ('[network]\nlan_address = "private-value"', "network"),
            ('[network]\nallow_egress = "private-value"', "network.allow_egress"),
            ('[network]\nallow_egress = [false]', "network.allow_egress[0]"),
            ('[[network.allow_egress]]', "network.allow_egress[0]"),
            ('[network]\nallow_egress = ["private-value:80"]', "network.allow_egress[0]"),
            ('[network]\nallow_egress = ["192.168.10.8:' + '9' * 5000 + '"]', "network.allow_egress[0]"),
        ]:
            with self.subTest(field=field):
                with self.assertRaises(box_policy.Error) as error:
                    self.parse("version = 1\n" + document)
                self.assertIn(f"example: boxes/task.toml: {field}:", str(error.exception))
                message = "".join(traceback.format_exception(error.exception))
                for value in ("private-value", "192.168.10.8", "999999"):
                    self.assertNotIn(value, message)
        with self.assertRaises(box_policy.Error):
            self.parse("version = 1\n[network]\nallow_egress = [" + "9" * 5000 + "]")

    def test_duplicate_egress_rules_after_normalization(self):
        for first, second in [
            ("192.168.10.8:4000", "192.168.10.8:4000/tcp"),
            ("[fd00:0000::1]:53/udp", "[fd00::1]:53/udp"),
        ]:
            with self.subTest(first=first):
                with self.assertRaises(box_policy.Error) as error:
                    self.parse(f'version = 1\n[network]\nallow_egress = ["{first}", "{second}"]')
                self.assertIn("network.allow_egress[1]: duplicate", str(error.exception))
                self.assertNotIn(second, str(error.exception))

    def test_default_egress_rules_are_inherited_and_extended_per_box(self):
        default = self.parse('version = 1\n[network]\nallow_egress = ["[fd00::1]:65535"]')
        task = self.parse('version = 1\n[network]\nallow_egress = ["[fd00::1]:65535/udp"]')
        empty = self.parse("version = 1\n[network]\nallow_egress = []")
        self.assertEqual(empty, box_policy.Policy())
        self.assertEqual(self.parse("version = 1\n[network]"), empty)
        combined = box_policy.combine([
            ("one", {"_default": default}),
            ("two", {"task": task, "empty": empty}),
        ], box="undeclared")
        self.assertEqual(combined, {
            "task": box_policy.Policy(allow_egress=default.allow_egress + task.allow_egress),
            "empty": default,
            "undeclared": default,
        })

        duplicate = self.parse('version = 1\n[network]\nallow_egress = ["[fd00:0::1]:65535/tcp"]')
        with self.assertRaises(box_policy.Error) as error:
            box_policy.combine([("one", {"_default": default}), ("two", {"task": duplicate})])
        self.assertIn("two: boxes/task.toml: network.allow_egress:", str(error.exception))
        self.assertIn("duplicates boxes/_default.toml from one", str(error.exception))
        self.assertNotIn("fd00", str(error.exception))

    def test_ssh_host_is_optional_and_strictly_boolean(self):
        path = "boxes/privileged.toml"
        for document in ["", "[ssh]", "[ssh]\nhost = false"]:
            self.assertIs(self.parse("version = 1\n" + document, path).host_ssh, False)
        enabled = self.parse("version = 1\n[ssh]\nhost = true", path)
        self.assertIs(enabled.host_ssh, True)
        self.assertEqual(enabled.allow_egress, ())
        for document, field in [
            ("ssh = false", "ssh"),
            ("[[ssh]]", "ssh"),
            ("[ssh]\nprivate-value = true", "ssh"),
            ("[ssh]\nhost = 0", "ssh.host"),
            ("[ssh]\nhost = 1", "ssh.host"),
            ('[ssh]\nhost = "private-value"', "ssh.host"),
        ]:
            with self.subTest(document=document), self.assertRaises(box_policy.Error) as error:
                self.parse("version = 1\n" + document, path)
            self.assertIn(f"example: {path}: {field}:", str(error.exception))
            self.assertNotIn("private-value", str(error.exception))

    def test_only_privileged_can_declare_ssh_host(self):
        for path in ["boxes/_default.toml", "boxes/task.toml"]:
            for value in ["false", "true"]:
                with self.subTest(path=path, value=value), self.assertRaisesRegex(
                        box_policy.Error, r"ssh\.host: only allowed in boxes/privileged\.toml"):
                    self.parse(f"version = 1\n[ssh]\nhost = {value}", path)

    def test_ssh_host_and_network_rules_are_independent(self):
        network = '[network]\nallow_egress = ["169.254.1.3:2222", "169.254.1.3:2222/udp"]'
        rules = (box_policy.EgressRule("169.254.1.3", 4, 2222),
                 box_policy.EgressRule("169.254.1.3", 4, 2222, "udp"))
        for path, ssh, enabled in [
            ("boxes/_default.toml", "", False),
            ("boxes/task.toml", "", False),
            ("boxes/privileged.toml", "[ssh]\nhost = false", False),
            ("boxes/privileged.toml", "[ssh]\nhost = true", True),
        ]:
            with self.subTest(path=path, ssh=ssh):
                policy = self.parse(f"version = 1\n{ssh}\n{network}", path)
                self.assertIs(policy.host_ssh, enabled)
                self.assertEqual(policy.allow_egress, rules)
        with self.assertRaisesRegex(box_policy.Error, r"network\.allow_egress\[0\]"):
            self.parse('version = 1\n[ssh]\nhost = true\n[network]\nallow_egress = ["127.0.0.1:22"]',
                       "boxes/privileged.toml")

    def test_valid_shared_paths_and_defaults(self):
        parsed = self.parse(
            'version = 1\n'
            '[[shared_paths]]\n'
            'path = "~/src/public"\n'
            'mode = "rw"\n'
            'allow_git = true\n'
            '[[shared_paths]]\n'
            'path = "/tmp/pylon-shared"\n'
            'mode = "ro"\n'
        )
        self.assertEqual(
            parsed,
            box_policy.Policy(
                repositories=(),
                shared_paths=(
                    box_policy.SharedPath(path="~/src/public", mode="rw", allow_git=True),
                    box_policy.SharedPath(path="/tmp/pylon-shared", mode="ro", allow_git=False),
                ),
            ),
        )
        self.assertEqual(self.parse("version = 1\nshared_paths = []\n"), box_policy.Policy())

    def test_shared_paths_reject_invalid_types_modes_and_reserved_paths(self):
        bad_docs = [
            'version = 1\nshared_paths = "nope"',
            'version = 1\nshared_paths = ["~/src/public"]',
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nextra = 1',
            'version = 1\n[[shared_paths]]\npath = "~/src/public"',
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "read"',
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nallow_git = "yes"',
            'version = 1\n[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nallow_git = 1',
            'version = 1\n[[shared_paths]]\npath = ""\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "relative/dir"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~other/dir"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/src/public/"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/src//public"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/src/../public"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/src/./public"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/tmp"\nmode = "rw"',
            'version = 1\n[[shared_paths]]\npath = "/tmp/pylon-gh"\nmode = "rw"',
            'version = 1\n[[shared_paths]]\npath = "/tmp/pylon-gh/sub"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/tmp/pylon-runtime-1000"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/home"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/run/box"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/gnu/store"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "/etc/passwd"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.ssh"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.cache"\nmode = "rw"',
            'version = 1\n[[shared_paths]]\npath = "~/.ssh/keys"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.codex"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.claude"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.config/opencode"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.config/agent-collaboration"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/share/keyrings"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/share/opencode"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.gemini"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.qoder"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.agents"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.lark-cli"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/share/lark-cli"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/bin"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/src/a,b"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = \'~/src/a"b\'\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.config"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.config/pylon"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/state/pylon"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/share/agent-policies"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/share/containers/storage"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/state/agents"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/state/agent-browser"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/state/agent-browser/published"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.local/state/agent-connect"\nmode = "ro"',
            'version = 1\n[[shared_paths]]\npath = "~/.paseo"\nmode = "ro"',
            (
                'version = 1\n'
                '[[shared_paths]]\npath = "~/src/public"\nmode = "ro"\n'
                '[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\n'
            ),
            (
                'version = 1\n'
                '[[shared_paths]]\npath = "~/src/public"\nmode = "ro"\n'
                '[[shared_paths]]\npath = "~/src/public/sub"\nmode = "rw"\n'
            ),
        ]
        for text in bad_docs:
            with self.subTest(text=text), self.assertRaises(box_policy.Error):
                self.parse(text)

    def test_shared_box_name_validation(self):
        for name in ("a", "a0-b1", "system-dev", "a" * 63):
            self.assertTrue(box_policy.valid_box_name(name))
        for name in ("", "Upper", "-lead", "trail-", "a--b", "has space", "a/b", "a_b",
                     "a" * 64, None, 1):
            self.assertFalse(box_policy.valid_box_name(name))

    def test_duplicate_boxes_never_merge_even_equal_or_empty_grants(self):
        empty = {"task": box_policy.Policy()}
        self.assertEqual(box_policy.combine([("one", empty), ("two", {})]), empty)
        with self.assertRaisesRegex(box_policy.Error, "also declared by one"):
            box_policy.combine([("one", empty), ("two", empty)])

    def test_default_policy_is_merged_into_every_box(self):
        default = box_policy.Policy(
            repositories=("owner/shared",),
            shared_paths=(box_policy.SharedPath("~/src/public", "rw", True),),
        )
        task = box_policy.Policy(
            repositories=("owner/task",),
            shared_paths=(box_policy.SharedPath("~/data", "ro"),),
        )
        combined = box_policy.combine([
            ("one", {"_default": default}),
            ("two", {"task": task, "empty": box_policy.Policy()}),
        ])
        self.assertEqual(combined, {
            "task": box_policy.Policy(
                repositories=("owner/shared", "owner/task"),
                shared_paths=(
                    box_policy.SharedPath("~/src/public", "rw", True),
                    box_policy.SharedPath("~/data", "ro"),
                ),
            ),
            "empty": default,
        })

    def test_default_policy_conflicts_and_duplicates_are_rejected(self):
        with self.assertRaisesRegex(box_policy.Error, "agent_connect.weixin"):
            box_policy.combine([("one", {"_default": box_policy.Policy(weixin=True)})], box="task")
        default = box_policy.Policy(("owner/shared",), (
            box_policy.SharedPath("~/src/public", "rw"),
        ))
        conflicts = [
            box_policy.Policy(("owner/shared",)),
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/src/public", "ro"),)),
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/src/public/sub", "ro"),)),
            box_policy.Policy(shared_paths=(box_policy.SharedPath("~/src", "ro"),)),
        ]
        for policy in conflicts:
            with self.subTest(policy=policy), self.assertRaisesRegex(
                    box_policy.Error, "boxes/task.toml: (github.repositories|shared_paths): .*_default"):
                box_policy.combine([("one", {"_default": default, "task": policy})])
        with self.assertRaisesRegex(box_policy.Error, "also declared by one"):
            box_policy.combine([
                ("one", {"_default": default}),
                ("two", {"_default": box_policy.Policy()}),
            ])


class ReaderTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.source = self.root / "source"
        self.source.mkdir()
        self.boxes = self.source / "boxes"
        self.boxes.mkdir()
        self.policy = self.boxes / "task.toml"
        self.policy.write_text('version = 1\n[github]\nrepositories = ["Owner/Repo"]\n')
        self.init_source(self.source)

    def init_source(self, source):
        skills.git(source, "init", "-q", "-b", "main")
        skills.git(source, "config", "user.name", "synthetic human")
        skills.git(source, "config", "user.email", "human@example.invalid")

    def commit(self, source=None):
        source = self.source if source is None else source
        skills.git(source, "add", "-A")
        skills.git(source, "commit", "-qm", "synthetic policy")
        return skills.git(source, "rev-parse", "HEAD")

    def read_both(self):
        commit = self.commit()
        return (box_policy.from_directory(self.source), box_policy.from_git(self.source, commit))

    def test_optional_directory_filters_and_refuses_symlinks(self):
        read = box_policy.from_optional_directory
        self.assertEqual(read(self.root / "missing"), {})
        (self.boxes / "_default.toml").write_text("version = 1\n")
        (self.boxes / "other.toml").write_text("invalid")
        self.assertEqual(set(read(self.source, only="task")), {"task", "_default"})
        link = self.root / "link"
        link.symlink_to(self.source)
        for root in (link, self.policy):
            with self.assertRaises(box_policy.Error):
                read(root, only="task")
        self.policy.unlink()
        self.policy.symlink_to("_default.toml")
        with self.assertRaises(box_policy.Error):
            read(self.source, only="task")

    def test_candidate_conflicts_with_local_boxes_block_installation(self):
        self.commit()
        local = self.root / "local"
        (local / "boxes").mkdir(parents=True)
        (local / "boxes/task.toml").write_text("version = 1\n")
        checkout = self.root / "installed"
        with self.assertRaisesRegex(skills.Error, "also declared"):
            skills.update_checkout(checkout, str(self.source), approve=lambda *args: None,
                                   local_boxes_root=local)
        self.assertFalse(checkout.exists())

    def test_local_and_committed_readers_return_the_same_canonical_policy(self):
        self.assertEqual(self.read_both(), ({"task": box_policy.Policy(("owner/repo",))},) * 2)

    def test_weixin_grant_survives_default_merge_only_for_named_box(self):
        (self.boxes / "_default.toml").write_text("version = 1\n[agent_connect]\nweixin = false\nfeishu = false\n")
        self.policy.write_text("version = 1\n[agent_connect]\nweixin = true\nfeishu = true\n")
        for found in self.read_both():
            policies = box_policy.combine([("source", found)], box="other")
            self.assertIs(policies["task"].weixin, True)
            self.assertIs(policies["other"].weixin, False)
            self.assertIs(policies["task"].feishu, True)
            self.assertIs(policies["other"].feishu, False)

    def test_default_cannot_enable_weixin(self):
        (self.boxes / "_default.toml").write_text("version = 1\n[agent_connect]\nweixin = true\n")
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit, only="other")]:
            with self.assertRaisesRegex(box_policy.Error, r"_default\.toml: agent_connect\.weixin"):
                read()

    def test_default_cannot_enable_feishu(self):
        (self.boxes / "_default.toml").write_text("version = 1\n[agent_connect]\nfeishu = true\n")
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit, only="other")]:
            with self.assertRaisesRegex(box_policy.Error, r"_default\.toml: agent_connect\.feishu"):
                read()
        with self.assertRaisesRegex(box_policy.Error, "agent_connect.feishu"):
            box_policy.combine([("one", {"_default": box_policy.Policy(feishu=True)})], box="task")

    def test_privileged_host_ssh_survives_default_merge_in_both_readers(self):
        (self.boxes / "_default.toml").write_text(
            'version = 1\n[network]\nallow_egress = ["192.168.1.5:22"]'
        )
        (self.boxes / "privileged.toml").write_text("version = 1\n[ssh]\nhost = true")
        for found in self.read_both():
            combined = box_policy.combine([("source", found)])
            self.assertIs(combined["task"].host_ssh, False)
            self.assertIs(combined["privileged"].host_ssh, True)
            self.assertEqual(combined["privileged"].allow_egress, (
                box_policy.EgressRule("192.168.1.5", 4, 22),
            ))

    def test_default_policy_is_read_and_applied_to_each_box(self):
        default_text = (
            'version = 1\n'
            '[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nallow_git = true\n'
        )
        default = box_policy.Policy(shared_paths=(
            box_policy.SharedPath("~/src/public", "rw", True),
        ))
        (self.boxes / "_default.toml").write_text(default_text, encoding="utf-8")
        commit = self.commit()
        expected = {"_default": default, "task": box_policy.Policy(("owner/repo",))}
        self.assertEqual(box_policy.from_directory(self.source), expected)
        self.assertEqual(box_policy.from_git(self.source, commit), expected)
        combined = box_policy.combine([
            ("source", box_policy.from_git(self.source, commit, only="task")),
        ], box="task")
        self.assertEqual(combined, {
            "task": box_policy.Policy(("owner/repo",), default.shared_paths),
        })

    def test_default_policy_applies_to_box_without_its_own_file(self):
        self.policy.unlink()
        (self.boxes / "_default.toml").write_text(
            'version = 1\n[github]\nrepositories = ["Owner/Shared"]\n', encoding="utf-8"
        )
        commit = self.commit()
        default = box_policy.Policy(("owner/shared",))
        self.assertEqual(box_policy.from_directory(self.source), {"_default": default})
        self.assertEqual(box_policy.from_git(self.source, commit), {"_default": default})
        self.assertEqual(
            box_policy.from_git(self.source, commit, only="task"), {"_default": default}
        )
        combined = box_policy.combine([
            ("source", box_policy.from_git(self.source, commit, only="task")),
        ], box="task")
        self.assertEqual(combined, {"task": default})

    def test_runtime_single_box_read_merges_default_from_another_source(self):
        default_text = (
            'version = 1\n'
            '[[shared_paths]]\npath = "~/src/public"\nmode = "rw"\nallow_git = true\n'
        )
        other = self.root / "other"
        (other / "boxes").mkdir(parents=True)
        (other / "boxes/_default.toml").write_text(default_text, encoding="utf-8")
        self.init_source(other)
        other_commit = self.commit(other)
        task_commit = self.commit()
        default = box_policy.Policy(shared_paths=(
            box_policy.SharedPath("~/src/public", "rw", True),
        ))
        expected = {"task": box_policy.Policy(("owner/repo",), default.shared_paths)}
        for found in [
            [
                ("common", box_policy.from_git(other, other_commit, source="common", only="task")),
                ("source", box_policy.from_git(self.source, task_commit, source="source", only="task")),
            ],
            [
                ("source", box_policy.from_git(self.source, task_commit, source="source", only="task")),
                ("common", box_policy.from_git(other, other_commit, source="common", only="task")),
            ],
        ]:
            self.assertEqual(found[0 if found[0][0] == "common" else 1][1], {"_default": default})
            self.assertEqual(box_policy.combine(found, box="task"), expected)

    def test_sync_removes_cross_source_permission_before_default_repository(self):
        common = self.root / "common"
        (common / "boxes").mkdir(parents=True)
        self.init_source(common)
        default = common / "boxes/_default.toml"
        default.write_text('version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n')
        original = self.commit(common)
        self.policy.write_text(
            'version = 1\n[github.permissions]\n"fixture-owner/one" = { checks = "read" }\n'
        )
        self.commit()
        installed = self.root / "installed"
        defaults, boxes = installed / "common", installed / "boxes"

        def sync(target, source, other):
            skills.update_checkout(target, str(source), approve=lambda *args: None,
                                   other_checkouts=[other])

        sync(defaults, common, boxes)
        sync(boxes, self.source, defaults)
        default.write_text("version = 1\n")
        revoked = self.commit(common)
        self.policy.write_text("version = 1\n")
        removed = self.commit()
        # The other source's new commit does not count until it has been accepted.
        with self.assertRaisesRegex(skills.Error, "github.permissions: repository is not in"):
            sync(defaults, common, boxes)
        self.assertEqual(skills.git(defaults, "rev-parse", "HEAD"), original)
        sync(boxes, self.source, defaults)
        self.assertEqual(skills.git(boxes, "rev-parse", "HEAD"), removed)
        sync(defaults, common, boxes)
        self.assertEqual(skills.git(defaults, "rev-parse", "HEAD"), revoked)

    def test_invalid_default_policy_is_rejected(self):
        (self.boxes / "_default.toml").write_text("version = 2\n", encoding="utf-8")
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit)]:
            with self.assertRaises(box_policy.Error):
                read()

    def test_missing_or_empty_boxes_directory(self):
        self.policy.unlink()
        self.boxes.rmdir()
        (self.source / "preferences.md").write_text("synthetic preferences")
        self.assertEqual(self.read_both(), ({}, {}))
        self.boxes.mkdir()
        self.assertEqual(box_policy.from_directory(self.source), {})

    def test_bad_names_and_nested_directories(self):
        for name in ["Task.toml", "-task.toml", "task--one.toml", "task-.toml", ".toml",
                     "task.txt", "task.TOML", "a_b.toml", "a\nb.toml", "a" * 64 + ".toml"]:
            path = self.boxes / name
            self.policy.rename(path)
            try:
                commit = self.commit()
                for read in [lambda: box_policy.from_directory(self.source),
                             lambda: box_policy.from_git(self.source, commit)]:
                    with self.subTest(name=name), self.assertRaises(box_policy.Error):
                        read()
            finally:
                path.rename(self.policy)
        self.policy.unlink()
        self.policy.mkdir()
        (self.policy / "nested").write_text("not a regular policy file")
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, self.commit())]:
            with self.assertRaises(box_policy.Error):
                read()

    def test_linked_files_and_linked_boxes_are_rejected_without_reading_targets(self):
        outside = self.root / "outside"
        outside.write_text("private-value")
        self.policy.unlink()
        self.policy.symlink_to(outside)
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit)]:
            with self.assertRaises(box_policy.Error) as error:
                read()
            self.assertNotIn("private-value", str(error.exception))
        self.policy.unlink()
        self.boxes.rmdir()
        self.boxes.symlink_to(self.root / "missing")
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit)]:
            with self.assertRaises(box_policy.Error):
                read()

    def test_maximum_length_box_name_is_accepted(self):
        name = "a" * 63
        path = self.boxes / f"{name}.toml"
        self.policy.rename(path)
        commit = self.commit()
        expected = {name: box_policy.Policy(("owner/repo",))}
        self.assertEqual(box_policy.from_directory(self.source), expected)
        self.assertEqual(box_policy.from_git(self.source, commit), expected)

    def test_boxes_file_invalid_encoding_and_invalid_toml(self):
        for data in [b"\xff", b"version = 1\n[[", b""]:
            self.policy.write_bytes(data)
            commit = self.commit()
            for read in [lambda: box_policy.from_directory(self.source),
                         lambda: box_policy.from_git(self.source, commit)]:
                with self.subTest(data=data), self.assertRaises(box_policy.Error):
                    read()
        self.policy.unlink()
        self.boxes.rmdir()
        self.boxes.write_text("not a directory")
        commit = self.commit()
        for read in [lambda: box_policy.from_directory(self.source),
                     lambda: box_policy.from_git(self.source, commit)]:
            with self.assertRaises(box_policy.Error):
                read()

    def test_fifo_is_rejected_without_blocking(self):
        self.policy.unlink()
        os.mkfifo(self.policy)
        with self.assertRaises(box_policy.Error):
            box_policy.from_directory(self.source)

    def test_read_failure_is_an_error_rather_than_an_empty_grant(self):
        with mock.patch("pylon.policy.box_policy.os.open", side_effect=PermissionError):
            with self.assertRaises(box_policy.Error):
                box_policy.from_directory(self.source)

    def test_observed_worktree_change_stops_local_check(self):
        parse = box_policy.parse
        def changing_parse(*args, **kwargs):
            result = parse(*args, **kwargs)
            self.policy.write_text("version = 2\n")
            return result
        with mock.patch("pylon.policy.box_policy.parse", side_effect=changing_parse):
            with self.assertRaisesRegex(box_policy.Error, "changed during check"):
                box_policy.from_directory(self.source)

    def test_directory_change_stops_local_check(self):
        parse = box_policy.parse
        def add_file(*args, **kwargs):
            result = parse(*args, **kwargs)
            (self.boxes / "new.toml").write_text("version = 1\n")
            return result
        with mock.patch("pylon.policy.box_policy.parse", side_effect=add_file):
            with self.assertRaisesRegex(box_policy.Error, "changed during check"):
                box_policy.from_directory(self.source)

    def test_gitlink_is_not_a_regular_policy_file(self):
        original = self.commit()
        skills.git(self.source, "update-index", "--add", "--cacheinfo",
                   f"160000,{original},boxes/task.toml")
        skills.git(self.source, "commit", "-qm", "synthetic gitlink")
        commit = skills.git(self.source, "rev-parse", "HEAD")
        with self.assertRaisesRegex(box_policy.Error, "regular file"):
            box_policy.from_git(self.source, commit)

    def test_update_command_compares_each_source_with_the_other_installed_sources(self):
        root = self.root / "installed"
        sources = {"one": "https://github.com/human/one.git",
                   "two": "https://github.com/human/two.git"}
        with mock.patch.object(skills, "update_checkout") as update:
            skills.update_sources(root, sources)
        self.assertEqual(update.call_args_list, [
            mock.call(root / "one", sources["one"], other_checkouts=[root / "two"]),
            mock.call(root / "two", sources["two"], other_checkouts=[root / "one"])])

    def test_git_reader_uses_fixed_objects_despite_worktree_and_ref_changes(self):
        original = self.commit()
        self.policy.write_text("version = 2\n")
        self.commit()
        self.assertEqual(box_policy.from_git(self.source, original),
                         {"task": box_policy.Policy(("owner/repo",))})
        with self.assertRaisesRegex(box_policy.Error, "full commit ID"):
            box_policy.from_git(self.source, "main")

    def test_conflicting_candidate_is_not_applied(self):
        self.commit()
        installed = self.root / "installed"
        other = self.root / "other"
        approve = lambda *args: None
        skills.update_checkout(installed, str(self.source), approve=approve)
        skills.update_checkout(other, str(self.source), approve=approve)
        before = skills.git(installed, "rev-parse", "HEAD")
        self.policy.write_text("version = 1\n")
        self.commit()
        with self.assertRaisesRegex(skills.Error, "also declared"):
            skills.update_checkout(installed, str(self.source), approve=approve,
                                   other_checkouts=[other])
        self.assertEqual(skills.git(installed, "rev-parse", "HEAD"), before)

    def check_cli(self, *sources):
        command = Path(__file__).resolve().parents[4] / "bin/pylon"
        return subprocess.run(["python3", str(command), "box-policy", "check", *map(str, sources)],
                              capture_output=True, text=True)

    def test_github_permissions_match_in_both_readers_and_cli(self):
        (self.boxes / "_default.toml").write_text(
            'version = 1\n[github]\nrepositories = ["fixture-owner/one"]\n'
            '[github.permissions]\n"fixture-owner/one" = { statuses = "read" }\n'
        )
        self.policy.write_text(
            'version = 1\n[github.permissions."Fixture-Owner/ONE"]\nchecks = "read"\n'
        )
        for found in self.read_both():
            policy = box_policy.combine([("source", found)])["task"]
            self.assertEqual(policy.github_permissions, (
                ("fixture-owner/one", (("checks", "read"), ("statuses", "read"))),
            ))
        result = self.check_cli(self.source)
        self.assertEqual(result.returncode, 0, result.stderr)
        for entry, reason in [
            ('"fixture-owner/one" = { unlisted-field = "read" }', "unsupported permission"),
            ('"fixture-owner/one" = { checks = "unlisted-value" }', "expected 'read'"),
            ('"fixture-owner/one" = { statuses = "read" }', "permission duplicates"),
            ('"fixture-owner/two" = { checks = "read" }', "repository is not in"),
        ]:
            self.policy.write_text("version = 1\n[github.permissions]\n" + entry)
            commit = self.commit()
            result = self.check_cli(self.source)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(result.stdout, "")
            self.assertIn(reason, result.stderr)
            for value in ("fixture-owner", "unlisted-field", "unlisted-value"):
                self.assertNotIn(value, result.stderr)
            for read in (lambda: box_policy.from_directory(self.source),
                         lambda: box_policy.from_git(self.source, commit)):
                with self.subTest(entry=entry), self.assertRaises(box_policy.Error) as error:
                    box_policy.combine([(str(self.source), read())])
                self.assertEqual(result.stderr.strip(), str(error.exception))

    def test_cli_checks_multiple_sources_and_reports_nonzero_on_failure(self):
        result = self.check_cli(self.source)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("1 box(es)", result.stdout)
        result = self.check_cli(self.source, self.source)
        self.assertEqual(result.returncode, 1)
        self.assertIn("also declared", result.stderr)
        self.policy.unlink()
        (self.boxes / "_default.toml").write_text("version = 1\n", encoding="utf-8")
        result = self.check_cli(self.source)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), "box policy format valid: 0 box(es), default policy present")
        (self.boxes / "_default.toml").unlink()
        self.policy.write_text('version = "private-value"')
        result = self.check_cli(self.source)
        self.assertEqual(result.returncode, 1)
        self.assertNotIn("private-value", result.stdout + result.stderr)


if __name__ == "__main__":
    unittest.main()
