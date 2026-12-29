"""Credential initialization uses synthetic files only; no login or network."""

import json
import os
from pathlib import Path
import stat
import tempfile
import unittest
from unittest.mock import patch

from pylon.box import codex_auth


class CodexAuthTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.host = self.root / "host"
        self.home = self.root / "box"
        self.host.mkdir(mode=0o700)
        self.home.mkdir(mode=0o700)
        (self.home / ".codex").mkdir(mode=0o700)
        self.source = self.host / "auth.json"
        self.target = self.home / ".codex/auth.json"
        self.content = b'{"OPENAI_API_KEY":"sk-synthetic-host-only"}\n'
        self.source.write_bytes(self.content)
        self.source.chmod(0o600)

    def initialize(self):
        return codex_auth.initialize(self.home, "copy-host", host_home=self.host)

    def test_configuration_defaults_to_copy_host_and_accepts_explicit_login(self):
        self.assertEqual(codex_auth.read_config(), "copy-host")
        config = self.root / "box.toml"
        for text, mode in (("", "copy-host"), ("[codex]", "copy-host"),
                           ('[codex]\nauth="shared"', "shared"),
                           ('[codex]\nauth="login"', "login"),
                           ('[codex]\nauth="copy-host"', "copy-host")):
            config.write_text(text)
            self.assertEqual(codex_auth.read_config(config), mode)
        for text in ('[codex]\nauth="host"', '[codex]\nauth=true', '[codex]\nauth=[]',
                     '[codex]\nextra=1', 'codex="copy-host"', '[github]\nrepositories=[]',
                     'secret="synthetic-secret"\ninvalid = ['):
            config.write_text(text)
            with self.subTest(text=text), self.assertRaises(ValueError) as error:
                codex_auth.read_config(config)
            self.assertNotIn("synthetic-secret", str(error.exception))

    def test_copy_is_private_independent_and_does_not_import_other_state(self):
        (self.host / "config.toml").write_text('[projects."/private"]\ntrust_level="trusted"')
        (self.host / "sessions").mkdir()
        self.assertEqual(self.initialize(), "copied")
        self.assertEqual(self.target.read_bytes(), self.content)
        self.assertEqual(stat.S_IMODE(self.target.stat().st_mode), 0o600)
        self.assertNotEqual(self.target.stat().st_ino, self.source.stat().st_ino)
        self.assertEqual(sorted(p.name for p in self.target.parent.iterdir()), ["auth.json"])
        self.target.write_text('{"OPENAI_API_KEY":"sk-synthetic-refreshed-in-box"}')
        self.assertEqual(self.source.read_bytes(), self.content)

    def test_existing_auth_is_retained_even_when_host_has_disappeared(self):
        self.assertEqual(self.initialize(), "copied")
        refreshed = b'{"OPENAI_API_KEY":"sk-synthetic-box-refreshed"}'
        self.target.write_bytes(refreshed)
        self.source.unlink()
        with patch.object(codex_auth, "host_credentials", side_effect=AssertionError("must not read host")):
            self.assertEqual(self.initialize(), "retained")
        self.assertEqual(self.target.read_bytes(), refreshed)

    def test_login_does_not_read_host_or_remove_box_credentials(self):
        with patch.object(codex_auth, "host_credentials", side_effect=AssertionError("must not read host")):
            self.assertEqual(codex_auth.initialize(self.home, "login"), "login")
            self.assertFalse(self.target.exists())
            self.target.write_bytes(self.content)
            self.assertEqual(codex_auth.initialize(self.home, "login"), "login")
            self.assertEqual(self.target.read_bytes(), self.content)

    def test_chatgpt_cache_is_copied_without_logging_or_reformatting(self):
        content = json.dumps({"auth_mode": "chatgpt", "tokens": {
            "access_token": "synthetic-access", "refresh_token": "synthetic-refresh",
            "id_token": "synthetic-id", "account_id": "synthetic-account"}}).encode()
        self.source.write_bytes(content)
        self.assertEqual(self.initialize(), "copied")
        self.assertEqual(self.target.read_bytes(), content)

    def test_codex_home_override_and_owner_home_fallback(self):
        with patch.dict(os.environ, {"CODEX_HOME": str(self.host)}):
            self.assertEqual(codex_auth.initialize(self.home, "copy-host"), "copied")
        self.target.unlink()
        with patch.dict(os.environ, {"CODEX_HOME": "relative"}):
            with self.assertRaisesRegex(ValueError, "absolute"):
                codex_auth.initialize(self.home, "copy-host")
        self.assertFalse(self.target.exists())
        self.host.rename(self.root / ".codex")
        with patch.dict(os.environ, {}, clear=True), patch.object(codex_auth.pwd, "getpwuid") as owner:
            owner.return_value.pw_dir = str(self.root)
            self.assertEqual(codex_auth.initialize(self.home, "copy-host"), "copied")

    def test_missing_or_invalid_source_leaves_no_partial_credentials(self):
        self.source.unlink()
        with self.assertRaises(FileNotFoundError):
            self.initialize()
        for content in (b'', b'synthetic-secret-not-json', b'{"secret":"synthetic-secret",',
                        b'[]', b'{}', b'{"OPENAI_API_KEY":null}',
                        b'{"tokens":{"access_token":"synthetic-access"}}', b'\xff',
                        b'x' * (codex_auth.MAX_AUTH_SIZE + 1)):
            self.source.write_bytes(content)
            self.source.chmod(0o600)
            with self.subTest(length=len(content)), self.assertRaises(ValueError) as error:
                self.initialize()
            self.assertNotIn("synthetic-secret", str(error.exception))
            self.assertEqual(list(self.target.parent.iterdir()), [])

    def test_non_file_host_storage_and_invalid_config_fail_without_copy(self):
        config = self.host / "config.toml"
        for store in ("keyring", "auto", "ephemeral"):
            config.write_text(f'cli_auth_credentials_store="{store}"')
            with self.subTest(store=store), self.assertRaisesRegex(ValueError, "file credential storage"):
                self.initialize()
            self.assertFalse(self.target.exists())
        config.write_text('secret="synthetic-secret"\n[invalid')
        with self.assertRaises(ValueError) as error:
            self.initialize()
        self.assertNotIn("synthetic-secret", str(error.exception))

    def test_host_config_symlinks_are_followed_without_importing_config(self):
        config = self.host / "config.toml"
        content = 'cli_auth_credentials_store="file"\nmodel="host-only-model"\n'
        for destination in (Path("config.toml.openai"), self.root / "shared-config.toml"):
            with self.subTest(destination=destination):
                settings = self.host / destination
                settings.write_text(content)
                config.symlink_to(destination)
                self.assertEqual(self.initialize(), "copied")
                self.assertEqual(self.target.read_bytes(), self.content)
                self.assertEqual(sorted(p.name for p in self.target.parent.iterdir()), ["auth.json"])
                self.assertTrue(config.is_symlink())
                self.assertEqual(settings.read_text(), content)
                self.assertEqual(self.source.read_bytes(), self.content)
            self.target.unlink(missing_ok=True)
            config.unlink()

    def test_linked_host_config_is_validated_before_copy(self):
        settings = self.host / "config.toml.openai"
        (self.host / "config.toml").symlink_to(settings.name)
        for store in ("keyring", "auto", "ephemeral"):
            settings.write_text(f'cli_auth_credentials_store="{store}"')
            with self.subTest(store=store), self.assertRaisesRegex(ValueError, "file credential storage"):
                self.initialize()
            self.assertFalse(self.target.exists())
        settings.write_text('secret="synthetic-secret"\n[invalid')
        with self.assertRaisesRegex(ValueError, "invalid host Codex configuration") as error:
            self.initialize()
        self.assertNotIn("synthetic-secret", str(error.exception))
        settings.unlink()
        os.mkfifo(settings, 0o600)
        with self.assertRaisesRegex(ValueError, "regular file"):
            self.initialize()
        self.assertEqual(list(self.target.parent.iterdir()), [])

    def test_broken_or_looping_host_config_links_fail_without_copy(self):
        config = self.host / "config.toml"
        for destination in ("missing-config.toml", "config.toml"):
            config.symlink_to(destination)
            with self.subTest(destination=destination), self.assertRaises(OSError):
                self.initialize()
            self.assertEqual(list(self.target.parent.iterdir()), [])
            config.unlink()

    def test_unsafe_source_and_destination_are_rejected(self):
        self.source.chmod(0o644)
        with self.assertRaisesRegex(ValueError, "private regular file"):
            self.initialize()
        self.source.chmod(0o600)
        saved = self.host / "saved"
        self.source.rename(saved)
        self.source.symlink_to(saved)
        with self.assertRaises(OSError):
            self.initialize()
        self.source.unlink()
        os.mkfifo(self.source, 0o600)
        with self.assertRaisesRegex(ValueError, "private regular file"):
            self.initialize()
        self.source.unlink()
        saved.rename(self.source)
        self.target.symlink_to(self.source)
        with self.assertRaisesRegex(ValueError, "private regular file"):
            self.initialize()
        self.assertEqual(self.source.read_bytes(), self.content)
        self.target.unlink()
        self.target.parent.chmod(0o755)
        with self.assertRaisesRegex(ValueError, "directory"):
            self.initialize()

    def test_write_failure_does_not_publish_partial_auth(self):
        with patch.object(codex_auth.os, "fsync", side_effect=OSError("synthetic write failure")):
            with self.assertRaises(OSError):
                self.initialize()
        self.assertEqual(list(self.target.parent.iterdir()), [])
        self.assertEqual(self.source.read_bytes(), self.content)

    def test_concurrent_login_wins_over_import(self):
        original_link = os.link
        content = b'{"OPENAI_API_KEY":"sk-synthetic-concurrent-login"}'

        def concurrent_login(*args, **kwargs):
            self.target.write_bytes(content)
            self.target.chmod(0o600)
            return original_link(*args, **kwargs)

        with patch.object(codex_auth.os, "link", side_effect=concurrent_login):
            self.assertEqual(self.initialize(), "retained")
        self.assertEqual(self.target.read_bytes(), content)
        self.assertEqual(sorted(p.name for p in self.target.parent.iterdir()), ["auth.json"])

    def test_shared_links_do_not_read_host_and_restore_missing_symlink(self):
        with patch.object(codex_auth, "host_credentials", side_effect=AssertionError("must not read host")):
            self.assertEqual(codex_auth.initialize(self.home, "shared"), "shared")
            self.assertEqual(os.readlink(self.home / ".codex/auth.json"), "/run/box-codex-auth/auth.json")
            self.assertEqual(os.readlink(self.home / ".codex/auth.lock"), "/run/box-codex-auth/auth.lock")
            # Idempotent on repeated calls.
            self.assertEqual(codex_auth.ensure_shared_links(self.home), "shared")
            # Restores missing auth.json symlink (e.g. after codex logout unlinked it).
            (self.home / ".codex/auth.json").unlink()
            self.assertEqual(codex_auth.ensure_shared_links(self.home), "shared")
            self.assertEqual(os.readlink(self.home / ".codex/auth.json"), "/run/box-codex-auth/auth.json")

    def test_shared_links_reject_conflicts_and_unsafe_paths_without_partial_links(self):
        with self.assertRaisesRegex(ValueError, "absolute"):
            codex_auth.ensure_shared_links(self.home, shared_mount="relative/path")

        # Pre-existing regular auth.lock rejects before creating auth.json symlink.
        lock = self.home / ".codex/auth.lock"
        lock.write_bytes(b"")
        with self.assertRaisesRegex(ValueError, "auth.lock"):
            codex_auth.ensure_shared_links(self.home)
        self.assertFalse((self.home / ".codex/auth.json").is_symlink())
        lock.unlink()

        # Pre-existing regular auth.json is preserved on conflict.
        self.target.write_bytes(self.content)
        self.target.chmod(0o600)
        with self.assertRaisesRegex(ValueError, "auth.json"):
            codex_auth.ensure_shared_links(self.home)
        self.assertEqual(self.target.read_bytes(), self.content)
        self.assertFalse(lock.is_symlink())
        self.target.unlink()

        # Symlink pointing elsewhere is rejected without leaking the foreign target.
        secret_target = "/tmp/private-elsewhere/auth.json"
        self.target.symlink_to(secret_target)
        with self.assertRaisesRegex(ValueError, "unexpected target") as error:
            codex_auth.ensure_shared_links(self.home)
        self.assertNotIn(secret_target, str(error.exception))
        self.assertEqual(os.readlink(self.target), secret_target)
        self.assertFalse(lock.is_symlink())
        self.target.unlink()

        # Non-private .codex directory is rejected.
        (self.home / ".codex").chmod(0o755)
        with self.assertRaisesRegex(ValueError, "private"):
            codex_auth.ensure_shared_links(self.home)
        (self.home / ".codex").chmod(0o700)

        # Symlinked .codex directory is rejected.
        other = self.root / "other-codex"
        other.mkdir(mode=0o700)
        (self.home / ".codex").rmdir()
        (self.home / ".codex").symlink_to(other)
        with self.assertRaises(OSError):
            codex_auth.ensure_shared_links(self.home)

    def test_shared_links_retry_recovers_after_second_symlink_failure(self):
        original_symlink = os.symlink
        calls = []

        def fail_second(src, dst, *args, **kwargs):
            calls.append(dst)
            if len(calls) == 2:
                raise OSError("synthetic disk full")
            return original_symlink(src, dst, *args, **kwargs)

        with patch.object(codex_auth.os, "symlink", side_effect=fail_second):
            with self.assertRaises(OSError):
                codex_auth.ensure_shared_links(self.home)
        self.assertEqual(os.readlink(self.home / ".codex/auth.json"), "/run/box-codex-auth/auth.json")
        self.assertFalse((self.home / ".codex/auth.lock").is_symlink())

        self.assertEqual(codex_auth.ensure_shared_links(self.home), "shared")
        self.assertEqual(os.readlink(self.home / ".codex/auth.json"), "/run/box-codex-auth/auth.json")
        self.assertEqual(os.readlink(self.home / ".codex/auth.lock"), "/run/box-codex-auth/auth.lock")


if __name__ == "__main__":
    unittest.main()
