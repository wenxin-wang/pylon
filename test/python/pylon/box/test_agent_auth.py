"""Unit tests for Claude Code, OpenCode and Antigravity auth, sync_auth and refresh_paseo."""

import json
import os
from pathlib import Path
import socket
import sqlite3
import stat
import struct
import sys
import tempfile
import threading
import unittest
from unittest import mock

from pylon.box import BoxError, Layout, agent_auth, create_box, lifecycle, refresh_paseo, secret_service, sync_auth
from pylon.box.config import PASEO_SOCKET_NAME


def _write_file(path, text, mode=0o600):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    os.chmod(path, mode)


def _credential(credential_id="first", revision=1, *, integration="example", active=True):
    return {
        "id": credential_id, "integrationID": integration, "active": active,
        "label": "test", "value": {"revision": revision},
    }


def _fake_opencode(profile):
    executable = profile / "bin/opencode"
    _write_file(executable, f"#!{Path(sys.executable).resolve()}\n" + r'''
import json
import os
from pathlib import Path
import sys

home = Path(os.environ["HOME"])
for key, relative in (("DATA", ".local/share"), ("CONFIG", ".config"),
                      ("CACHE", ".cache"), ("STATE", ".local/state")):
    assert Path(os.environ["XDG_" + key + "_HOME"]) == home / relative
assert str(Path(__file__).parent) in os.environ["PATH"].split(":")
assert not any(k.startswith(("GEMINI_", "OPENAI_", "ANTHROPIC_", "PASEO_")) for k in os.environ)
data = home / ".local/share/opencode"
db = data / "opencode.db"
_, auth, action, standalone, *ids = sys.argv
assert auth == "auth" and standalone == "--standalone"
assert len(ids) == (2 if action == "logout" else 0)
if action != "import":
    assert os.fstat(0).st_rdev == os.stat("/dev/null").st_rdev
with (data / "calls").open("a") as trace:
    trace.write(action + "\n")
if not db.exists() or not db.stat().st_size:
    legacy = data / "auth.json"
    old = json.loads(legacy.read_text()) if legacy.exists() else {}
    db.write_text(json.dumps([
        {"id": "legacy", "integrationID": key, "active": True, "value": value}
        for key, value in old.items()
    ]))
if action == "export":
    sys.stdout.write(db.read_text())
    sys.exit(1 if db.read_text() == "fail-export" else 0)
rows = json.loads(db.read_text())
if action == "logout":
    if ids[0] == "unknown":
        sys.exit(1)
    active = any(r["active"] and [r["integrationID"], r["id"]] == ids for r in rows)
    rows = [r for r in rows if [r["integrationID"], r["id"]] != ids]
    if active:
        for row in rows:
            if row["integrationID"] == ids[0]:
                row["active"] = True
                break
elif action == "import":
    for row in json.load(sys.stdin):
        if any(r["id"] == row["id"] for r in rows):
            continue
        if any(r["integrationID"] == row["integrationID"] for r in rows):
            row["active"] = False
        rows.append(row)
        marker = data / "fail-import"
        if marker.exists():
            marker.unlink()
            db.write_text(json.dumps(rows))
            print("synthetic-failure-output", file=sys.stderr)
            print("synthetic-failure-output")
            sys.exit(1)
else:
    sys.exit(1)
db.write_text(json.dumps(rows))
''', mode=0o755)
    return executable


class OpenCodeAuthTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="pylon-opencode-")
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.host = self.root / "host"
        self.box = self.root / "box"
        self.box.mkdir()
        self.opencode = _fake_opencode(self.root / "guest")
        self.host_db = self.host / ".local/share/opencode/opencode.db"
        self.box_db = self.box / ".local/share/opencode/opencode.db"
        _write_file(self.host_db, json.dumps([_credential()]))

    def sync(self, *, force=False, allow_missing=False):
        return agent_auth.initialize_opencode(
            self.box, "copy-host", host_home=self.host, force=force,
            allow_missing=allow_missing, opencode_bin=self.opencode,
        )

    def calls(self):
        return self.box_db.with_name("calls").read_text().splitlines()

    def test_lifecycle_prefers_guest_then_host_then_path(self):
        guest, host = self.root / "guest", self.root / "host-profile"
        host_binary = _fake_opencode(host)
        path_binary = _fake_opencode(self.root / "path")
        with mock.patch.dict(os.environ, PATH=str(path_binary.parent)):
            for binary in (self.opencode, host_binary, path_binary):
                self.assertEqual(lifecycle._opencode_bin(guest, host), binary.resolve())
                binary.unlink()
            self.assertIsNone(lifecycle._opencode_bin(guest, host))

    def test_copy_database_with_clean_environment_and_retain_without_host(self):
        _write_file(self.host_db.with_name("auth.json"), '{"obsolete":true}')
        with mock.patch.dict(os.environ, {
            "GEMINI_API_KEY": "unused", "OPENAI_BASE_URL": "unused",
            "ANTHROPIC_BASE_URL": "unused", "PASEO_HOME": "unused",
        }):
            self.assertEqual(self.sync(), "copied")
        self.assertEqual(json.loads(self.box_db.read_text()), [_credential()])
        self.assertFalse(self.box_db.with_name("auth.json").exists())
        self.assertEqual(stat.S_IMODE(self.box_db.stat().st_mode), 0o600)
        self.assertEqual(stat.S_IMODE(self.box_db.parent.stat().st_mode), 0o700)
        self.host_db.unlink()
        self.assertEqual(self.sync(), "retained")
        self.assertEqual(self.calls(), ["export", "import", "export", "export"])

    def test_empty_database_is_not_auth_and_config_is_copied(self):
        _write_file(self.box_db, "[]", mode=0o644)
        config = Path(".config/opencode/opencode.json")
        _write_file(self.host / config, '{"model":"example"}')
        self.assertEqual(self.sync(), "copied")
        self.assertEqual(json.loads(self.box_db.read_text()), [_credential()])
        self.assertEqual(stat.S_IMODE(self.box_db.stat().st_mode), 0o600)
        self.assertEqual((self.box / config).read_bytes(), (self.host / config).read_bytes())
        self.assertEqual(self.calls(), ["export", "export", "import", "export"])

    def test_force_replaces_matching_and_new_ids_and_removes_stale_legacy(self):
        legacy = self.box_db.with_name("auth.json")
        for new_id in ("first", "another"):
            with self.subTest(new_id=new_id):
                _write_file(legacy, '{"obsolete":true}')
                _write_file(self.box_db, json.dumps([_credential(), _credential("extra", integration="other")]))
                expected = _credential(new_id, revision=2)
                _write_file(self.host_db, json.dumps([expected]))
                _write_file(self.box_db.with_name("calls"), "")
                self.assertEqual(self.sync(force=True), "copied")
                self.assertEqual(self.calls(), ["export", "logout", "logout", "import", "export"])
                self.assertEqual(json.loads(self.box_db.read_text()), [expected])
                self.assertFalse(legacy.exists())

    def test_force_handles_first_open_migration_and_imports_active_first(self):
        legacy = self.box_db.with_name("auth.json")
        _write_file(legacy, '{"example":{"revision":0}}')
        active = _credential("second")
        inactive = _credential(active=False)
        _write_file(self.host_db, json.dumps([inactive, active]))
        self.assertEqual(self.sync(), "retained")
        self.assertFalse(self.box_db.exists())
        self.assertEqual(self.sync(force=True), "copied")
        self.assertEqual(json.loads(self.box_db.read_text()), [active, inactive])
        self.assertFalse(legacy.exists())

    def test_restore_after_partial_import_does_not_expose_output(self):
        previous = [_credential(revision=0)]
        _write_file(self.box_db, json.dumps(previous))
        legacy = self.box_db.with_name("auth.json")
        _write_file(legacy, "{}")
        self.box_db.with_name("fail-import").touch()
        with self.assertRaisesRegex(ValueError, "auth import failed") as caught:
            self.sync(force=True)
        self.assertNotIn("synthetic-failure-output", str(caught.exception))
        self.assertEqual(json.loads(self.box_db.read_text()), previous)
        self.assertTrue(legacy.exists())
        self.assertEqual(self.calls(), ["export", "logout", "import", "export", "logout", "import", "export"])

    def test_first_partial_import_is_cleared_for_ordinary_retry(self):
        expected = [_credential(), _credential("second", active=False)]
        _write_file(self.host_db, json.dumps(expected))
        _write_file(self.box_db.with_name("fail-import"), "")
        with self.assertRaisesRegex(ValueError, "auth import failed"):
            self.sync()
        self.assertEqual(json.loads(self.box_db.read_text()), [])
        self.assertEqual(self.sync(), "copied")
        self.assertEqual(json.loads(self.box_db.read_text()), expected)

    def test_partial_logout_restores_only_removed_records(self):
        previous = [_credential("old"), _credential("unsupported", integration="unknown"),
                    _credential("other", active=False)]
        _write_file(self.box_db, json.dumps(previous))
        with self.assertRaisesRegex(ValueError, "auth logout failed"):
            self.sync(force=True)
        self.assertCountEqual(json.loads(self.box_db.read_text()), previous)
        self.assertEqual(self.calls(), ["export", "logout", "logout", "logout", "import", "export"])

    def test_failed_cleanup_still_cleans_and_restores_other_integrations(self):
        previous = _credential("old")
        stuck = _credential("stuck", integration="unknown")
        _write_file(self.box_db, json.dumps([previous]))
        _write_file(self.host_db, json.dumps([stuck, _credential()]))
        auth = agent_auth._opencode_auth

        def fail_after_import(*args, **kwargs):
            result = auth(*args, **kwargs)
            if stuck in kwargs.get("records", []):
                raise ValueError("import failed")
            return result

        with mock.patch.object(agent_auth, "_opencode_auth", fail_after_import):
            with self.assertRaisesRegex(ValueError, "OpenCode replacement failed and recovery failed"):
                self.sync(force=True)
        self.assertCountEqual(json.loads(self.box_db.read_text()), [stuck, previous])

    def test_recovery_must_verify_content_active_state_and_export_success(self):
        previous = [_credential()]
        for result in ([_credential(revision=2)], [_credential(active=False)], ValueError("export failed")):
            run = mock.Mock(side_effect=[ValueError("logout failed"), result])
            with self.assertRaisesRegex(ValueError, "OpenCode replacement failed and recovery failed"):
                agent_auth._replace_opencode(run, previous, [])

    def test_login_during_host_export_is_retained_without_copying_config(self):
        _write_file(self.box_db, "[]", mode=0o644)
        self.box_db.parent.chmod(0o755)
        config = Path(".config/opencode/opencode.json")
        _write_file(self.host / config, '{"model":"example"}')
        local = [_credential("local")]
        export = agent_auth._host_opencode

        def login(*args):
            self.box_db.write_text(json.dumps(local))
            return export(*args)

        with mock.patch.object(agent_auth, "_host_opencode", login):
            self.assertEqual(self.sync(), "retained")
        self.assertEqual(self.calls(), ["export", "export"])
        self.assertEqual(json.loads(self.box_db.read_text()), local)
        self.assertFalse((self.box / config).exists())
        self.assertEqual(stat.S_IMODE(self.box_db.stat().st_mode), 0o644)
        self.assertEqual(stat.S_IMODE(self.box_db.parent.stat().st_mode), 0o755)

    def test_login_during_import_is_reported_as_a_conflict(self):
        auth = agent_auth._opencode_auth

        def login(args, env, fds, action, *ids, **kwargs):
            result = auth(args, env, fds, action, *ids, **kwargs)
            if action == "import":
                local = _credential("local")
                if replace:
                    new_db = self.box_db.with_name("new.db")
                    _write_file(new_db, json.dumps([local]))
                    new_db.replace(self.box_db)
                else:
                    rows = json.loads(self.box_db.read_text())
                    self.box_db.write_text(json.dumps([*rows, local]))
            return result

        with mock.patch.object(agent_auth, "_opencode_auth", login):
            for replace in (False, True):
                with self.subTest(replace=replace):
                    _write_file(self.box_db, "[]")
                    with self.assertRaisesRegex(ValueError, "credentials changed during sync"):
                        self.sync()
                    self.assertIn(_credential("local"), json.loads(self.box_db.read_text()))

    def test_same_id_login_survives_verification_and_failed_import_cleanup(self):
        local = _credential(revision=2)
        auth = agent_auth._opencode_auth

        def login(args, env, fds, action, *ids, **kwargs):
            result = auth(args, env, fds, action, *ids, **kwargs)
            if action == "import" and kwargs["records"] == [_credential()]:
                self.box_db.write_text(json.dumps([local]))
                if fail:
                    raise ValueError("import failed")
            return result

        with mock.patch.object(agent_auth, "_opencode_auth", login):
            for force in (False, True):
                for fail in (False, True):
                    with self.subTest(force=force, fail=fail):
                        _write_file(self.box_db, json.dumps([_credential(revision=0)] if force else []))
                        error = "recovery failed" if fail else "credentials changed during sync"
                        with self.assertRaisesRegex(ValueError, error):
                            self.sync(force=force)
                        self.assertEqual(json.loads(self.box_db.read_text()), [local])

    def test_export_errors_do_not_leak_or_change_box(self):
        for value in ("synthetic-failure-output", "{}", "[null]", '[{"id":"synthetic-failure-output"}]',
                      '[{"id":"","integrationID":"example"}]', '[{"id":1,"integrationID":"example"}]'):
            with self.subTest(value=value):
                _write_file(self.host_db, value)
                with self.assertRaisesRegex(ValueError, "invalid OpenCode") as caught:
                    self.sync(force=True)
                self.assertNotIn("synthetic-failure-output", str(caught.exception))
        _write_file(self.host_db, "fail-export")
        with self.assertRaisesRegex(ValueError, "auth export failed") as caught:
            self.sync(force=True)
        self.assertNotIn("fail-export", str(caught.exception))
        self.assertFalse(self.box_db.exists())

    def test_rejects_symlinks_in_data_paths(self):
        outside = self.root / "outside"
        _write_file(outside, "[]", mode=0o644)
        for home in (self.box, self.host):
            for rel in (".local", ".local/share", ".local/share/opencode"):
                path = home / rel
                path.parent.mkdir(parents=True, exist_ok=True)
                original = path.with_name("original")
                if path.exists():
                    path.rename(original)
                path.symlink_to(original)
                with self.subTest(home=home, rel=rel), self.assertRaises((OSError, ValueError)):
                    self.sync(force=True)
                path.unlink()
                if original.exists():
                    original.rename(path)
        for target in (self.box_db, self.box_db.with_name("auth.json"), self.host_db):
            target.parent.mkdir(parents=True, exist_ok=True)
            target.unlink(missing_ok=True)
            target.symlink_to(outside)
            for force in (False, True):
                with self.subTest(target=target, force=force), self.assertRaises((OSError, ValueError)):
                    self.sync(force=force)
                self.assertTrue(target.is_symlink())
            target.unlink()
        self.assertEqual(outside.read_text(), "[]")
        self.assertEqual(stat.S_IMODE(outside.stat().st_mode), 0o644)

    def test_host_db_requires_opencode_and_private_mode_even_with_legacy(self):
        _write_file(self.host_db.with_name("auth.json"), '{"legacy":true}')
        with self.assertRaisesRegex(ValueError, "opencode executable"):
            agent_auth.initialize_opencode(self.box, "copy-host", host_home=self.host, allow_missing=True)
        self.host_db.chmod(0o640)
        with self.assertRaisesRegex(ValueError, "private"):
            self.sync()
        self.assertFalse(self.host_db.with_name("calls").exists())

    def test_rejects_linked_sqlite_sidecars_before_logout(self):
        _write_file(self.box_db, json.dumps([_credential("old")]))
        for suffix in ("-wal", "-shm", "-journal"):
            link = self.box_db.with_name("opencode.db" + suffix)
            link.symlink_to(self.host_db)
            with self.subTest(suffix=suffix), self.assertRaisesRegex(ValueError, "regular file"):
                self.sync(force=True)
            link.unlink()
        outside = self.root / "outside"
        outside.touch()
        self.box_db.with_name("opencode.db-wal").hardlink_to(outside)
        with self.assertRaisesRegex(ValueError, "regular file"):
            self.sync(force=True)
        self.assertFalse(self.box_db.with_name("calls").exists())

    def test_rejects_linked_or_non_regular_host_sidecars(self):
        for suffix in ("-wal", "-shm", "-journal"):
            path = self.host_db.with_name("opencode.db" + suffix)
            path.symlink_to(self.host_db)
            with self.subTest(suffix=suffix), self.assertRaises(OSError):
                self.sync()
            path.unlink()
            os.mkfifo(path)
            with self.subTest(suffix=suffix), self.assertRaisesRegex(ValueError, "regular file"):
                self.sync()
            path.unlink()

    def test_host_snapshot_reads_committed_wal_without_touching_source(self):
        self.host_db.write_bytes(b"")
        _write_file(self.host_db.with_name("auth.json"), '{"legacy":true}')
        writer = sqlite3.connect(self.host_db)
        self.addCleanup(writer.close)
        writer.execute("PRAGMA journal_mode=WAL")
        writer.execute("CREATE TABLE example (n INTEGER)")
        writer.execute("PRAGMA wal_checkpoint(TRUNCATE)")
        writer.execute("INSERT INTO example VALUES (42)")
        writer.commit()

        def host_files():
            return {p.name: (p.stat().st_mtime_ns, p.read_bytes()) for p in self.host_db.parent.iterdir()}

        before = host_files()
        self.assertTrue(before["opencode.db-wal"][1])
        with agent_auth._opencode_data(self.host) as source, agent_auth._opencode_snapshot(source) as data:
            snapshot = Path(os.readlink(f"/proc/self/fd/{data}"))
            self.assertEqual(stat.S_IMODE(snapshot.stat().st_mode), 0o700)
            self.assertFalse((snapshot / "auth.json").exists())
            reader = sqlite3.connect(snapshot / "opencode.db")
            try:
                self.assertEqual(reader.execute("SELECT n FROM example").fetchall(), [(42,)])
            finally:
                reader.close()
        self.assertFalse(snapshot.exists())
        self.assertEqual(before, host_files())

    def test_host_snapshot_discards_copy_if_journal_appears(self):
        copy = agent_auth.shutil.copyfileobj

        def write_during_copy(source, dest):
            copy(source, dest)
            self.host_db.with_name("opencode.db-wal").touch()

        with mock.patch.object(agent_auth.shutil, "copyfileobj", write_during_copy):
            with self.assertRaisesRegex(ValueError, "changed while copying"):
                self.sync()
        self.assertFalse(self.box_db.exists())

    def test_empty_host_db_never_revives_legacy_or_migrates_host(self):
        _write_file(self.host_db.with_name("auth.json"), '{"legacy":true}')
        for contents in ("[]", ""):
            with self.subTest(contents=contents):
                _write_file(self.host_db, contents)
                before = self.host_db.stat()
                self.assertEqual(self.sync(allow_missing=True), "absent")
                self.assertEqual(self.host_db.stat().st_mtime_ns, before.st_mtime_ns)
                self.assertEqual(self.host_db.read_text(), contents)
                self.assertFalse(self.host_db.with_name("calls").exists())
                self.assertFalse(self.box_db.with_name("auth.json").exists())
                self.assertFalse(self.box_db.exists())

    def test_legacy_copy_requires_missing_host_and_box_databases(self):
        self.host_db.unlink()
        legacy = self.host_db.with_name("auth.json")
        _write_file(legacy, '{"legacy":true}')
        self.assertEqual(self.sync(), "copied")
        self.assertEqual(self.box_db.with_name("auth.json").read_bytes(), legacy.read_bytes())
        self.assertFalse(self.box_db.exists())
        _write_file(self.box_db, json.dumps([_credential()]))
        with self.assertRaisesRegex(ValueError, "will not migrate"):
            self.sync(force=True)
        self.assertEqual(json.loads(self.box_db.read_text()), [_credential()])

    def test_legacy_copy_rejects_database_created_during_sync(self):
        self.host_db.unlink()
        _write_file(self.host_db.with_name("auth.json"), '{"legacy":true}')
        export = agent_auth._host_opencode

        def create_database(*args):
            _write_file(self.box_db, "[]")
            return export(*args)

        with mock.patch.object(agent_auth, "_host_opencode", create_database):
            for force in (False, True):
                with self.subTest(force=force), self.assertRaisesRegex(ValueError, "will not migrate"):
                    self.sync(force=force)
                self.assertFalse(self.box_db.with_name("auth.json").exists())
                self.box_db.unlink()

    def test_config_only_retains_concurrent_login(self):
        self.host_db.unlink()
        config = Path(".config/opencode/opencode.json")
        _write_file(self.host / config, '{"model":"example"}')

        def login(*args):
            _write_file(target, contents)
            return [], None

        with mock.patch.object(agent_auth, "_host_opencode", login):
            for target, contents in ((self.box_db, json.dumps([_credential()])),
                                     (self.box_db.with_name("auth.json"), '{"local":true}')):
                with self.subTest(target=target.name):
                    self.assertEqual(self.sync(), "retained")
                    self.assertFalse((self.box / config).exists())
                    self.assertEqual(target.read_text(), contents)
                    target.unlink()

    def test_concurrent_file_creation_does_not_count_as_copy(self):
        self.host_db.unlink()
        config = Path(".config/opencode/opencode.json")
        _write_file(self.host / config, '{"model":"example"}')
        write = agent_auth._atomic_write_private

        def create_first(path, content, **kwargs):
            write(path, b'{"local":true}', **kwargs)
            return write(path, content, **kwargs)

        with mock.patch.object(agent_auth, "_atomic_write_private", create_first):
            self.assertEqual(self.sync(), "retained")
            self.assertEqual((self.box / config).read_text(), '{"local":true}')
            (self.box / config).unlink()
            _write_file(self.host_db.with_name("auth.json"), '{"legacy":true}')
            self.assertEqual(self.sync(), "retained")
            self.assertEqual(self.box_db.with_name("auth.json").read_text(), '{"local":true}')
            self.assertFalse((self.box / config).exists())

    def test_empty_config_is_copied_and_can_reset_existing_config(self):
        self.host_db.unlink()
        config = Path(".config/opencode/opencode.json")
        _write_file(self.host / config, "{}")
        self.assertEqual(self.sync(), "copied")
        self.assertEqual((self.box / config).read_text(), "{}")
        _write_file(self.box / config, '{"model":"example"}')
        self.assertEqual(self.sync(force=True), "copied")
        self.assertEqual((self.box / config).read_text(), "{}")


class AgentAuthTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="pylon-agent-auth-")
        self.root = Path(self.tmp.name)
        self.host_home = self.root / "host"
        self.box_home = self.root / "box"
        self.host_home.mkdir(mode=0o700)
        self.box_home.mkdir(mode=0o700)

    def tearDown(self):
        self.tmp.cleanup()

    def test_models_rejects_non_regular_files(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.host_home / rel
        target = self.box_home / rel
        source.parent.mkdir(parents=True)
        os.mkfifo(source)
        with self.assertRaisesRegex(ValueError, "regular file"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        self.assertFalse(target.parent.exists())
        source.unlink()
        source.write_text("# host")
        target.parent.mkdir(parents=True)
        os.mkfifo(target)
        with self.assertRaisesRegex(ValueError, "regular file"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home, force=True)
        self.assertTrue(target.is_fifo())

    def test_models_rejects_host_symlink_and_oversized_file(self):
        rel = Path(".config/agent-collaboration/models.toml")
        source = self.host_home / rel
        source.parent.mkdir(parents=True)
        other = self.host_home / "other"
        other.write_text("# other")
        source.symlink_to(other)
        with self.assertRaises(OSError):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        source.unlink()
        source.write_bytes(b"x" * (agent_auth.MAX_FILE_SIZE + 1))
        with self.assertRaisesRegex(ValueError, "too large"):
            agent_auth.sync_models(self.box_home, host_home=self.host_home)
        self.assertFalse((self.box_home / rel).exists())

    def test_models_never_follows_box_symlinks(self):
        rel = Path(".config/agent-collaboration/models.toml")
        _write_file(self.host_home / rel, "# host")
        outside = self.root / "outside"
        _write_file(outside / rel, "# unchanged", mode=0o644)
        for i in range(len(rel.parts) + 1):
            part = Path(*rel.parts[:i])
            home = self.box_home / f"box-{i}"
            link = home / part
            link.parent.mkdir(parents=True, exist_ok=True)
            link.symlink_to(outside / part)
            for force in (False, True):
                with self.subTest(part=part, force=force), self.assertRaises((OSError, ValueError)):
                    agent_auth.sync_models(home, host_home=self.host_home, force=force)
                self.assertTrue(link.is_symlink())
                self.assertEqual((outside / rel).read_text(), "# unchanged")
                self.assertEqual(stat.S_IMODE((outside / rel).stat().st_mode), 0o644)

    def test_claude_copies_settings_symlink_without_host_hooks(self):
        target = self.host_home / ".claude/settings.json.new-api"
        _write_file(
            target,
            json.dumps({
                "env": {
                    "ANTHROPIC_AUTH_TOKEN": "test-token",
                    "ANTHROPIC_BASE_URL": "https://api.example.invalid",
                },
                "model": "claude-opus-5-5",
                "skipDangerousModePermissionPrompt": True,
                "hooks": {"SessionStart": [{"command": "/host/only/hook.sh"}]},
            }),
            mode=0o644,
        )
        (self.host_home / ".claude/settings.json").symlink_to(target)

        # Pre-existing box hooks must be preserved when auth settings are merged.
        _write_file(
            self.box_home / ".claude/settings.json",
            json.dumps({"hooks": {"PreCompact": [{"command": "/run/box-agent-policy/hook"}]}}),
            mode=0o600,
        )

        result = agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home)
        self.assertEqual(result, "copied")

        box_settings = json.loads((self.box_home / ".claude/settings.json").read_text(encoding="utf-8"))
        self.assertEqual(box_settings["env"]["ANTHROPIC_AUTH_TOKEN"], "test-token")
        self.assertEqual(box_settings["model"], "claude-opus-5-5")
        self.assertTrue(box_settings["skipDangerousModePermissionPrompt"])
        self.assertEqual(box_settings["hooks"], {"PreCompact": [{"command": "/run/box-agent-policy/hook"}]})
        self.assertEqual(stat.S_IMODE((self.box_home / ".claude/settings.json").stat().st_mode), 0o600)

        claude_json = json.loads((self.box_home / ".claude.json").read_text(encoding="utf-8"))
        self.assertTrue(claude_json["hasCompletedOnboarding"])

        # Subsequent initialization without force retains existing credentials.
        self.assertEqual(
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )

    def test_claude_copies_oauth_credentials_and_rejects_world_readable(self):
        creds = self.host_home / ".claude/.credentials.json"
        _write_file(creds, json.dumps({"claudeAiOauth": {"accessToken": "tok"}}), mode=0o644)
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home)

        os.chmod(creds, 0o600)
        self.assertEqual(
            agent_auth.initialize_claude(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        copied = self.box_home / ".claude/.credentials.json"
        self.assertEqual(json.loads(copied.read_text(encoding="utf-8"))["claudeAiOauth"]["accessToken"], "tok")
        self.assertEqual(stat.S_IMODE(copied.stat().st_mode), 0o600)

    def test_claude_allow_missing_and_login_mode(self):
        self.assertEqual(
            agent_auth.initialize_claude(
                self.box_home, "copy-host", host_home=self.host_home, allow_missing=True
            ),
            "absent",
        )
        with self.assertRaisesRegex(ValueError, "no credentials"):
            agent_auth.initialize_claude(
                self.box_home, "copy-host", host_home=self.host_home, allow_missing=False
            )
        self.assertEqual(agent_auth.initialize_claude(self.box_home, "login"), "login")

    def test_opencode_copies_auth_and_config_and_force_updates(self):
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth", "access": "a1", "refresh": "r1", "expires": 0}}),
            mode=0o600,
        )
        _write_file(
            self.host_home / ".config/opencode/opencode.json",
            json.dumps({"model": "github-copilot/gemini-4-neon"}),
            mode=0o644,
        )

        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        box_auth = self.box_home / ".local/share/opencode/auth.json"
        box_cfg = self.box_home / ".config/opencode/opencode.json"
        self.assertEqual(stat.S_IMODE(box_auth.stat().st_mode), 0o600)
        self.assertEqual(stat.S_IMODE(box_cfg.stat().st_mode), 0o600)
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a1"
        )

        # Retained without force.
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth", "access": "a2", "refresh": "r2", "expires": 0}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a1"
        )

        # Force replaces with updated host credentials.
        self.assertEqual(
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home, force=True),
            "copied",
        )
        self.assertEqual(
            json.loads(box_auth.read_text(encoding="utf-8"))["github-copilot"]["access"], "a2"
        )

    def test_opencode_rejects_world_readable_auth_json(self):
        _write_file(
            self.host_home / ".local/share/opencode/auth.json",
            json.dumps({"github-copilot": {"type": "oauth"}}),
            mode=0o644,
        )
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_opencode(self.box_home, "copy-host", host_home=self.host_home)

    def test_opencode_retains_or_replaces_config_link_without_following_it(self):
        rel = Path(".config/opencode/opencode.json")
        _write_file(self.host_home / rel, '{"model": "example"}')
        local = self.root / "local.json"
        local.write_text("{}")
        link = self.box_home / rel
        link.parent.mkdir(parents=True)
        link.symlink_to(local)
        for force, result in ((False, "retained"), (True, "copied")):
            self.assertEqual(agent_auth.initialize_opencode(
                self.box_home, "copy-host", host_home=self.host_home, force=force,
            ), result)
            self.assertEqual(link.is_symlink(), not force)
            self.assertEqual(local.read_text(), "{}")

    def test_antigravity_copies_unified_and_legacy_files_and_force_switches(self):
        unified_src = self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified"
        _write_file(
            unified_src,
            json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "u1"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home),
            "copied",
        )
        box_unified = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified"
        box_flag = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified-session"
        self.assertTrue(box_unified.is_file())
        self.assertTrue(box_flag.is_file())
        self.assertEqual(stat.S_IMODE(box_unified.stat().st_mode), 0o600)
        self.assertEqual(stat.S_IMODE(box_flag.stat().st_mode), 0o600)

        # Retained without force.
        _write_file(
            unified_src,
            json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "u2"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home),
            "retained",
        )
        self.assertEqual(
            json.loads(box_unified.read_text(encoding="utf-8"))["token"]["access_token"], "u1"
        )

        # Switch host to legacy token and force-sync: removes stale unified files.
        unified_src.unlink()
        legacy_src = self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token"
        _write_file(
            legacy_src,
            json.dumps({"auth_method": "oauth", "token": {"access_token": "l1"}}),
            mode=0o600,
        )
        self.assertEqual(
            agent_auth.initialize_antigravity(
                self.box_home, "copy-host", host_home=self.host_home, force=True
            ),
            "copied",
        )
        box_legacy = self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token"
        self.assertTrue(box_legacy.is_file())
        self.assertFalse(box_unified.exists())
        self.assertFalse(box_flag.exists())
        self.assertEqual(
            json.loads(box_legacy.read_text(encoding="utf-8"))["token"]["access_token"], "l1"
        )

    def test_antigravity_rejects_world_readable_token_file(self):
        _write_file(
            self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified",
            json.dumps({"unified": True}),
            mode=0o644,
        )
        with self.assertRaisesRegex(ValueError, "private"):
            agent_auth.initialize_antigravity(self.box_home, "copy-host", host_home=self.host_home)

    def test_antigravity_keyring_fallback_and_locked_handling(self):
        queries = []

        def fake_keyring(attrs):
            queries.append(dict(attrs))
            if attrs == {"service": "gemini", "username": "antigravity-unified"}:
                return json.dumps({"auth_method": "oauth", "unified": True}).encode("utf-8")
            return None

        self.assertEqual(
            agent_auth.initialize_antigravity(
                self.box_home,
                "copy-host",
                host_home=self.host_home,
                keyring_reader=fake_keyring,
            ),
            "copied",
        )
        self.assertEqual(queries, [{"service": "gemini", "username": "antigravity-unified"}])
        self.assertTrue(
            (self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified").is_file()
        )
        self.assertTrue(
            (self.box_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified-session").is_file()
        )

        # Locked keyring fails explicitly when allow_missing=False, degrades to absent when True.
        def locked_keyring(_attrs):
            raise secret_service.SecretServiceLockedError("keyring is locked")

        box2 = self.root / "box-locked"
        box2.mkdir(mode=0o700)
        self.assertEqual(
            agent_auth.initialize_antigravity(
                box2,
                "copy-host",
                host_home=self.host_home,
                allow_missing=True,
                keyring_reader=locked_keyring,
            ),
            "absent",
        )
        with self.assertRaisesRegex(ValueError, "locked"):
            agent_auth.initialize_antigravity(
                box2,
                "copy-host",
                host_home=self.host_home,
                allow_missing=False,
                keyring_reader=locked_keyring,
            )

    def test_antigravity_settings_create_merge_and_retain(self):
        path = self.box_home / ".gemini/antigravity-cli/settings.json"
        agent_auth.ensure_antigravity_settings(self.box_home)
        self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o600)
        self.assertEqual(json.loads(path.read_text()), {"permissions": {"allow": ["read_file(/gnu/store)"]}})

        for rules in ({}, {"ask": ["read_file(.env)"]}, {"allow": ["command(git)"], "deny": ["read_file(id_rsa)"]}):
            with self.subTest(rules=rules):
                settings = {"theme": "中文主题", "ratio": 0.25, "permissions": rules}
                path.write_text(json.dumps(settings))
                agent_auth.ensure_antigravity_settings(self.box_home)
                rules.setdefault("allow", []).append("read_file(/gnu/store)")
                self.assertEqual(json.loads(path.read_text()), settings)

        # A matching rule leaves the original formatting and mode alone.
        _write_file(path, json.dumps(settings), mode=0o644)
        before = path.stat()
        agent_auth.ensure_antigravity_settings(self.box_home)
        self.assertEqual(path.read_text(), json.dumps(settings))
        self.assertEqual(path.stat().st_ino, before.st_ino)
        self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o644)

    def test_antigravity_settings_bound_nested_array_output(self):
        path = self.box_home / ".gemini/antigravity-cli/settings.json"
        data = {"values": [0] * 10000}
        for _ in range(80):
            data["values"] = [data["values"]]
        _write_file(path, json.dumps(data))
        agent_auth.ensure_antigravity_settings(self.box_home)
        data["permissions"] = {"allow": ["read_file(/gnu/store)"]}
        self.assertEqual(json.loads(path.read_text()), data)

    def test_antigravity_settings_reject_invalid_input(self):
        path = self.box_home / ".gemini/antigravity-cli/settings.json"
        for content in (
            "{not-json", "[]", '{"permissions": null}', '{"permissions": []}',
            '{"permissions": {"deny": ["read_file(.env)"], "deny": []}}',
            '{"ratio": 0.1234567890123456789}', '{"ratio": 1e400}',
            '{"permissions": {"allow": null}}', '{"permissions": {"allow": "read_file(/gnu/store)"}}',
        ):
            with self.subTest(content=content):
                _write_file(path, content)
                with self.assertRaises(ValueError):
                    agent_auth.ensure_antigravity_settings(self.box_home)
                self.assertEqual(path.read_text(), content)

    def test_antigravity_settings_reject_symlinks(self):
        outside = self.root / "outside"
        outside.mkdir()
        for relative in (".gemini", ".gemini/antigravity-cli", ".gemini/antigravity-cli/settings.json"):
            with self.subTest(relative=relative):
                link = self.box_home / relative
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(outside)
                with self.assertRaises(OSError):
                    agent_auth.ensure_antigravity_settings(self.box_home)
                self.assertTrue(link.is_symlink())
                link.unlink()
        self.assertEqual(list(outside.iterdir()), [])

    def test_secret_service_dbus_wire_protocol_roundtrip(self):
        bus_path = self.root / "fake-dbus.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(str(bus_path))
        srv.listen(4)
        srv.settimeout(2.0)

        mode = {"locked": False, "closed": False}

        def send_reply(conn, reply_serial, body_sig, write_body):
            body = secret_service._DBusWriter()
            if write_body:
                write_body(body)
            hdr = secret_service._DBusWriter()
            hdr.u8(ord("l"))
            hdr.u8(2)  # METHOD_RETURN
            hdr.u8(0)
            hdr.u8(1)
            hdr.u32(len(body.buf))
            hdr.u32(reply_serial + 100)
            fields = [(5, "u", reply_serial)]
            if body_sig:
                fields.append((8, "g", body_sig))

            def write_fields(w):
                for code, fsig, val in fields:
                    w.align(8)
                    w.u8(code)
                    if fsig == "u":
                        w.variant("u", lambda x, v=val: x.u32(v))
                    else:
                        w.variant("g", lambda x, v=val: x.signature(v))

            hdr.array(8, write_fields)
            hdr.align(8)
            conn.sendall(bytes(hdr.buf) + bytes(body.buf))

        def read_exact(conn, count):
            buf = bytearray()
            while len(buf) < count:
                chunk = conn.recv(count - len(buf))
                if not chunk:
                    return None
                buf.extend(chunk)
            return bytes(buf)

        def serve_dbus():
            for _ in range(2):
                try:
                    conn, _ = srv.accept()
                except OSError:
                    break
                with conn:
                    conn.settimeout(2.0)
                    # Read "\0AUTH EXTERNAL ...\r\n"
                    line = bytearray()
                    while not line.endswith(b"\r\n"):
                        c = conn.recv(1)
                        if not c:
                            return
                        line.extend(c)
                    conn.sendall(b"OK 12345678\r\n")
                    line = bytearray()
                    while not line.endswith(b"\r\n"):
                        c = conn.recv(1)
                        if not c:
                            return
                        line.extend(c)
                    while True:
                        fixed = read_exact(conn, 16)
                        if fixed is None:
                            break
                        _, _, _, _, body_len, serial, fields_len = struct.unpack("<BBBBIII", fixed)
                        fpad = secret_service._pad(16 + fields_len, 8)
                        fbytes = read_exact(conn, fields_len + fpad)
                        _bbytes = read_exact(conn, body_len)
                        reader = secret_service._DBusReader(fbytes)
                        member = None
                        while reader.pos < fields_len:
                            reader.align(8)
                            code = reader.u8()
                            vsig = reader.signature()
                            val = reader.string() if vsig in ("s", "o") else (
                                reader.signature() if vsig == "g" else reader.u32()
                            )
                            if code == 3:
                                member = val
                        if member == "Hello":
                            send_reply(conn, serial, "s", lambda w: w.string(":1.99"))
                        elif member == "OpenSession":
                            send_reply(
                                conn, serial, "vo",
                                lambda w: (w.variant("s", lambda x: x.string("")), w.objpath("/s/1")),
                            )
                        elif member == "SearchItems":
                            if mode["locked"]:
                                send_reply(
                                    conn, serial, "aoao",
                                    lambda w: (
                                        w.array(4, lambda _a: None),
                                        w.array(4, lambda a: a.objpath("/item/locked")),
                                    ),
                                )
                            else:
                                send_reply(
                                    conn, serial, "aoao",
                                    lambda w: (
                                        w.array(4, lambda a: a.objpath("/item/1")),
                                        w.array(4, lambda _a: None),
                                    ),
                                )
                        elif member == "GetSecret":
                            payload = b'{"unified":true,"token":{"access_token":"tok-dbus"}}'
                            def write_secret(w):
                                w.align(8)
                                w.objpath("/s/1")
                                w.array(1, lambda _a: None)
                                w.array(1, lambda a: a.buf.extend(payload))
                                w.string("text/plain")
                            send_reply(conn, serial, "(oayays)", write_secret)
                        elif member == "Close":
                            mode["closed"] = True
                            send_reply(conn, serial, "", None)

        thread = threading.Thread(target=serve_dbus, daemon=True)
        thread.start()
        try:
            addr = f"unix:path={bus_path},guid=deadbeef"
            got = secret_service.lookup_secret(
                {"service": "gemini", "username": "antigravity-unified"}, address=addr
            )
            self.assertEqual(got, b'{"unified":true,"token":{"access_token":"tok-dbus"}}')
            self.assertTrue(mode["closed"])

            mode["locked"] = True
            with self.assertRaises(secret_service.SecretServiceLockedError):
                secret_service.lookup_secret(
                    {"service": "gemini", "username": "antigravity-unified"}, address=addr
                )
        finally:
            srv.close()
            thread.join(timeout=2)

    def test_sync_auth_and_refresh_paseo_with_fake_daemon(self):
        layout = Layout(
            state_root=self.root / "state",
            runtime_root=self.root / "runtime",
            host_config=self.root / "host.toml",
            sources_root=self.root / "sources",
            session_notes_dir=self.root / "notes",
            owner_home=self.host_home,
            owner_name="tester",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        guest_profile = self.root / "guest-profile"
        (guest_profile / "bin").mkdir(parents=True)

        _fake_opencode(guest_profile)
        db = Path(".local/share/opencode/opencode.db")
        _write_file(self.host_home / db, json.dumps([_credential()]))
        meta = create_box(
            layout,
            "dev-multi",
            codex_auth_mode="login",
            claude_auth_mode="login",
            opencode_auth_mode="copy-host",
            box_profile=guest_profile,
            host_home=self.host_home,
        )
        self.assertEqual(meta["opencode_auth_result"], "copied")
        box_db = layout.box_home("dev-multi") / db
        self.assertEqual(json.loads(box_db.read_text()), [_credential()])
        self.assertEqual(meta["claude_auth_result"], "login")

        # Prepare a fake running podman + unix socket + fake paseo CLI.
        run_dir = layout.box_run_dir("dev-multi")
        run_dir.mkdir(parents=True)
        sock_path = run_dir / PASEO_SOCKET_NAME

        stop_event = threading.Event()
        ws_requests = []
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(str(sock_path))
        srv.listen(4)
        srv.settimeout(0.2)

        def _read_exact(conn, buf, n):
            while len(buf) < n:
                chunk = conn.recv(4096)
                if not chunk:
                    return None
                buf.extend(chunk)
            out = bytes(buf[:n])
            del buf[:n]
            return out

        def _send_ws_text(conn, obj):
            payload = json.dumps(obj).encode("utf-8")
            header = bytearray([0x81])
            if len(payload) < 126:
                header.append(len(payload))
            else:
                header.append(126)
                header.extend(len(payload).to_bytes(2, "big"))
            conn.sendall(bytes(header) + payload)

        def serve_ws():
            while not stop_event.is_set():
                try:
                    conn, _ = srv.accept()
                except socket.timeout:
                    continue
                except OSError:
                    break
                with conn:
                    conn.settimeout(1.0)
                    buf = bytearray()
                    while b"\r\n\r\n" not in buf:
                        try:
                            chunk = conn.recv(4096)
                        except OSError:
                            break
                        if not chunk:
                            break
                        buf.extend(chunk)
                    if b"\r\n\r\n" not in buf:
                        continue
                    del buf[:buf.index(b"\r\n\r\n") + 4]
                    conn.sendall(b"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\r\n")
                    while True:
                        try:
                            head = _read_exact(conn, buf, 2)
                            if head is None:
                                break
                            b1, b2 = head[0], head[1]
                            masked = bool(b2 & 0x80)
                            length = b2 & 0x7F
                            if length == 126:
                                ext = _read_exact(conn, buf, 2)
                                if ext is None:
                                    break
                                length = int.from_bytes(ext, "big")
                            mask = _read_exact(conn, buf, 4) if masked else None
                            payload = _read_exact(conn, buf, length)
                            if payload is None:
                                break
                            if mask is not None:
                                payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
                            if (b1 & 0x0F) == 1:
                                msg = json.loads(payload.decode("utf-8"))
                                ws_requests.append(msg)
                                if isinstance(msg, dict) and msg.get("type") == "hello":
                                    _send_ws_text(conn, {
                                        "type": "session",
                                        "message": {"type": "status", "payload": {"status": "server_info"}},
                                    })
                                    continue
                                inner = msg.get("message") if isinstance(msg, dict) else None
                                if isinstance(inner, dict) and inner.get("type") == "refresh_providers_snapshot_request":
                                    _send_ws_text(conn, {
                                        "type": "session",
                                        "message": {
                                            "type": "refresh_providers_snapshot_response",
                                            "payload": {
                                                "acknowledged": True,
                                                "requestId": inner.get("requestId"),
                                            },
                                        },
                                    })
                                    break
                        except OSError:
                            break

        thread = threading.Thread(target=serve_ws, daemon=True)
        thread.start()

        fake_podman = self.root / "fake-podman"
        _write_file(
            fake_podman,
            "#!/bin/sh\necho running\n",
            mode=0o755,
        )
        paseo_log = self.root / "paseo.log"
        agents_file = self.root / "agents.json"
        agents_file.write_text(json.dumps([]), encoding="utf-8")
        fake_paseo = self.root / "fake-paseo"
        _write_file(
            fake_paseo,
            f"""#!/usr/bin/env python3
import json, sys
from pathlib import Path
Path({str(paseo_log)!r}).open("a").write(" ".join(sys.argv[1:]) + "\\n")
if sys.argv[1] == "restart":
    print(json.dumps({{"restarted": True}}))
elif sys.argv[1] == "ls":
    print(Path({str(agents_file)!r}).read_text())
elif sys.argv[1] == "provider":
    print(json.dumps([{{"id": "claude", "status": "ready"}}, {{"id": "opencode", "status": "ready"}}]))
""",
            mode=0o755,
        )

        try:
            # 1) Updating opencode when idle automatically restarts Paseo.
            _write_file(self.host_home / db, json.dumps([_credential(revision=2)]))
            synced = sync_auth(
                layout,
                "dev-multi",
                agents=("opencode",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced["agents"], {"opencode": "copied"})
            self.assertTrue(synced["paseo_refreshed"])
            self.assertEqual(synced["paseo_refresh_mode"], "restart")
            self.assertEqual(len(synced["providers"]), 2)

            self.assertEqual(json.loads(box_db.read_text()), [_credential(revision=2)])

            # 2) Updating claude only uses non-disruptive WS refresh without restart.
            _write_file(
                self.host_home / ".claude/.credentials.json",
                json.dumps({"claudeAiOauth": {"accessToken": "tok-1"}}),
                mode=0o600,
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_claude = sync_auth(
                layout,
                "dev-multi",
                agents=("claude",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_claude["paseo_refresh_mode"], "soft")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))
            self.assertTrue(any(
                isinstance(m.get("message"), dict)
                and m["message"].get("type") == "refresh_providers_snapshot_request"
                for m in ws_requests
            ))

            # 2b) Updating antigravity also uses non-disruptive WS refresh without restart.
            _write_file(
                self.host_home / ".gemini/antigravity-cli/antigravity-oauth-token-unified",
                json.dumps({"auth_method": "oauth", "unified": True, "token": {"access_token": "agy-1"}}),
                mode=0o600,
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_agy = sync_auth(
                layout,
                "dev-multi",
                agents=("antigravity",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_agy["agents"], {"antigravity": "copied"})
            self.assertEqual(synced_agy["paseo_refresh_mode"], "soft")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))
            self.assertTrue(any(
                m.get("type") == "hello"
                and isinstance(m.get("capabilities"), dict)
                and m["capabilities"].get("all_providers") is True
                for m in ws_requests
            ))
            self.assertTrue(any(
                isinstance(m.get("message"), dict)
                and m["message"].get("type") == "refresh_providers_snapshot_request"
                and m["message"].get("providers") == ["antigravity"]
                for m in ws_requests
            ))

            # 3) Updating opencode while an agent is running defers restart and soft-refreshes instead.
            agents_file.write_text(
                json.dumps([{"id": "agent-1", "shortId": "a1", "status": "running"}]),
                encoding="utf-8",
            )
            paseo_log.write_text("", encoding="utf-8")
            ws_requests.clear()
            synced_busy = sync_auth(
                layout,
                "dev-multi",
                agents=("opencode",),
                force=True,
                host_home=self.host_home,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(synced_busy["paseo_refresh_mode"], "soft_deferred")
            self.assertEqual(len(synced_busy["running_agents"]), 1)
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertFalse(any(line.startswith("restart ") for line in calls))

            # 4) refresh_paseo refuses restart when an agent is running unless --force or --soft.
            with self.assertRaisesRegex(BoxError, "running agent"):
                refresh_paseo(
                    layout,
                    "dev-multi",
                    podman_bin=fake_podman,
                    paseo_bin=fake_paseo,
                )

            soft_res = refresh_paseo(
                layout,
                "dev-multi",
                restart=False,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(soft_res["mode"], "soft")

            forced_res = refresh_paseo(
                layout,
                "dev-multi",
                force=True,
                podman_bin=fake_podman,
                paseo_bin=fake_paseo,
            )
            self.assertEqual(forced_res["mode"], "restart")
            calls = paseo_log.read_text(encoding="utf-8").splitlines()
            self.assertTrue(any(line.startswith("restart --host unix://") for line in calls))
            self.assertTrue(any(line.startswith("provider ls --host unix://") for line in calls))
        finally:
            stop_event.set()
            srv.close()
            thread.join(timeout=2)

    def test_refresh_paseo_fails_when_box_not_running(self):
        layout = Layout(
            state_root=self.root / "state",
            runtime_root=self.root / "runtime",
            host_config=self.root / "host.toml",
            sources_root=self.root / "sources",
            session_notes_dir=self.root / "notes",
            owner_home=self.host_home,
            owner_name="tester",
            uid=os.getuid(),
            gid=os.getgid(),
        )
        guest_profile = self.root / "guest-profile"
        (guest_profile / "bin").mkdir(parents=True)
        create_box(
            layout,
            "stopped-box",
            codex_auth_mode="login",
            claude_auth_mode="login",
            opencode_auth_mode="login",
            box_profile=guest_profile,
            host_home=self.host_home,
        )
        fake_podman = self.root / "fake-podman-absent"
        _write_file(fake_podman, "#!/bin/sh\necho Error: no such container >&2\nexit 1\n", mode=0o755)
        with self.assertRaisesRegex(BoxError, "not running"):
            refresh_paseo(layout, "stopped-box", podman_bin=fake_podman)


if __name__ == "__main__":
    unittest.main()
