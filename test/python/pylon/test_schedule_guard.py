"""Unit tests for pylon.schedule_guard."""

import argparse
from contextlib import contextmanager, redirect_stderr, redirect_stdout
from datetime import datetime, timedelta, timezone
import io
import os
from pathlib import Path
import sqlite3
import tempfile
import unittest
from unittest.mock import patch

from pylon import schedule_guard
from pylon.agent_connect.paseo import RequestError, Target, Unavailable


class FakePaseo:
    def __init__(self, directory: Path, *, server: str = "srv_1"):
        self.server = server
        self.directory = str(directory)
        self.schedules = {}
        self.agents = {}
        self.recovery = {}
        self.restored = []
        self.titles = []
        self.fail_on = {}
        self.on_call = {}
        self.title_accepted = True

    def add_run(
        self,
        *,
        schedule_id="sched_1",
        schedule_name="每日调研",
        run_id="run_1",
        workspace_id="wks_1",
        agent_id="agt_1",
        run_status="running",
        run_error=None,
        archived_at=None,
        started_at="2026-12-24T01:00:00+00:00",
        ended_at=None,
        isolation="local",
        archive_on_finish=True,
        worktree=False,
        workspace_name="research-trial",
        project_name="research-trial",
        target_type="new-agent",
    ):
        record = self.schedules.setdefault(schedule_id, {
            "id": schedule_id,
            "name": schedule_name,
            "target": {},
            "runs": [],
        })
        record["name"] = schedule_name
        record["target"] = {
            "type": target_type,
            "config": {
                "cwd": self.directory,
                "isolation": isolation,
                "archiveOnFinish": archive_on_finish,
            },
        }
        record["runs"] = [r for r in record["runs"] if r["id"] != run_id]
        record["runs"].append({
            "id": run_id,
            "startedAt": started_at,
            "endedAt": ended_at,
            "status": run_status,
            "error": run_error,
            "agentId": agent_id,
            "workspaceId": workspace_id,
        })
        self.agents[agent_id] = {
            "agent": {
                "id": agent_id,
                "workspaceId": workspace_id,
                "cwd": self.directory,
                "archivedAt": archived_at,
                "labels": {
                    "paseo.schedule-id": schedule_id,
                    "paseo.schedule-run": run_id,
                },
            },
            "project": {
                "projectName": project_name,
                "workspaceName": workspace_name,
                "checkout": {"isPaseoOwnedWorktree": worktree},
            },
        }
        if archived_at:
            self.recovery[workspace_id] = {
                "workspaceId": workspace_id,
                "kind": "recoverable",
                "action": "unarchive",
            }
        else:
            self.recovery[workspace_id] = {
                "workspaceId": workspace_id,
                "kind": "unavailable",
                "reason": "workspace_not_archived",
            }

    def identify(self, agent_id, workspace_id):
        if not agent_id or not workspace_id:
            raise Unavailable("请从 Paseo 会话内发送。")
        data = self.agents.get(agent_id)
        if not data or data["agent"]["workspaceId"] != workspace_id:
            raise Unavailable("原会话已不存在或工作区不匹配。")
        row = data["agent"]
        labels = row.get("labels") or {}
        target = Target(
            self.server,
            workspace_id,
            agent_id,
            row["cwd"],
            labels.get("paseo.schedule-id"),
            labels.get("paseo.schedule-run"),
        )
        return target, row, data["project"]

    def scheduled_run(self, target):
        record = self.schedules.get(target.schedule)
        if not record:
            raise Unavailable("找不到原任务。")
        run = next((r for r in record["runs"] if r["id"] == target.run), None)
        if not run or run["agentId"] != target.agent or run["workspaceId"] != target.workspace:
            raise Unavailable("原运行记录已失效。")
        return record, run

    def call(self, method, **fields):
        hook = self.on_call.get(method)
        if hook:
            hook(fields)
        if method in self.fail_on:
            err = self.fail_on[method]
            if callable(err):
                err(fields)
            else:
                raise err
        if method == "schedule/list":
            return {"schedules": [{"id": sid} for sid in self.schedules]}
        if method == "schedule/inspect":
            return {"schedule": self.schedules.get(fields["scheduleId"])}
        if method == "fetch_agent_request":
            data = self.agents.get(fields["agentId"])
            if not data:
                return {"agent": None, "project": None}
            return data
        if method == "workspace.recovery.inspect.request":
            return {"state": self.recovery[fields["workspaceId"]]}
        if method == "workspace.recovery.restore.request":
            ws_id = fields["workspaceId"]
            self.restored.append(ws_id)
            for data in self.agents.values():
                if data["agent"]["workspaceId"] == ws_id:
                    data["agent"]["archivedAt"] = None
            self.recovery[ws_id] = {
                "workspaceId": ws_id,
                "kind": "unavailable",
                "reason": "workspace_not_archived",
            }
            return {"accepted": True, "workspaceId": ws_id}
        if method == "workspace.title.set.request":
            ws_id = fields["workspaceId"]
            title = fields["title"]
            if not self.title_accepted:
                return {"accepted": False, "workspaceId": ws_id}
            self.titles.append((ws_id, title))
            for data in self.agents.values():
                if data["agent"]["workspaceId"] == ws_id:
                    data["project"]["workspaceName"] = title
            return {"accepted": True, "workspaceId": ws_id}
        raise AssertionError(f"unexpected call: {method} {fields}")


class ScheduleGuardTests(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.state = self.tmp / "state"
        self.workdir = self.tmp / "research-trial"
        self.workdir.mkdir()
        self.sock = self.tmp / "paseo.sock"
        self.paseo = FakePaseo(self.workdir)

    @contextmanager
    def _connected(self, env=None):
        @contextmanager
        def _fake_connect(path):
            yield self.paseo

        environ = {"PASEO_AGENT_ID": "agt_1", "PASEO_WORKSPACE_ID": "wks_1"}
        if env is not None:
            environ = env
        with patch.object(schedule_guard, "connect", side_effect=_fake_connect), \
             patch.dict(os.environ, environ, clear=False):
            yield

    def _row(self, run_id="run_1"):
        with sqlite3.connect(self.state / "runs.sqlite3") as db:
            db.row_factory = sqlite3.Row
            return db.execute("SELECT * FROM runs WHERE run_id=?", (run_id,)).fetchone()

    def test_register_done_and_sweep_skips_completed(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            info = schedule_guard.record_status(self.state, self.sock, "open", note="每日调研")
            self.assertEqual(info["status"], "open")
            self.assertEqual(self._row()["note"], "每日调研")
            self.assertEqual(schedule_guard.sweep(self.state, self.sock), [
                {"run_id": "run_1", "workspace_id": "wks_1", "outcome": "running"},
            ])
            schedule_guard.record_status(self.state, self.sock, "done")
            self.assertEqual(self._row()["status"], "done")
            self.assertEqual(self._row()["note"], "每日调研")

        self.paseo.add_run(
            run_status="succeeded",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:01+00:00",
        )
        with patch.object(schedule_guard, "connect", side_effect=AssertionError("should not connect")):
            self.assertEqual(schedule_guard.sweep(self.state, self.sock), [])
        self.assertEqual(self.paseo.restored, [])

    def test_unfinished_auto_archived_run_is_restored_once(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res, [{"run_id": "run_1", "workspace_id": "wks_1", "outcome": "restored"}])
        self.assertEqual(self.paseo.restored, ["wks_1"])
        self.assertEqual(self.paseo.titles, [("wks_1", "【未完成】每日调研 · 2026-12-24")])
        self.assertEqual(self._row()["status"], "restored")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T02:00:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            self.assertEqual(schedule_guard.sweep(self.state, self.sock), [])
        self.assertEqual(self.paseo.restored, ["wks_1"])

    def test_done_committed_during_sweep_is_not_overwritten(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )

        # Simulate agent committing `done` right after sweep reads initial pending list.
        def commit_done_mid_sweep(_fields):
            with sqlite3.connect(self.state / "runs.sqlite3") as db, db:
                db.execute("UPDATE runs SET status='done' WHERE run_id='run_1'")

        self.paseo.on_call["schedule/list"] = commit_done_mid_sweep
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res, [])
        self.assertEqual(self.paseo.restored, [])
        self.assertEqual(self._row()["status"], "done")

    def test_single_run_rpc_rejection_does_not_block_later_runs(self):
        self.paseo.add_run(
            run_id="run_1", agent_id="agt_1", workspace_id="wks_1", run_status="running",
        )
        self.paseo.add_run(
            run_id="run_2", agent_id="agt_2", workspace_id="wks_2", run_status="running",
        )
        with self._connected({"PASEO_AGENT_ID": "agt_1", "PASEO_WORKSPACE_ID": "wks_1"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        with self._connected({"PASEO_AGENT_ID": "agt_2", "PASEO_WORKSPACE_ID": "wks_2"}):
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_id="run_1", agent_id="agt_1", workspace_id="wks_1", run_status="succeeded",
            archived_at="2026-12-24T01:01:00+00:00", ended_at="2026-12-24T01:01:02+00:00",
        )
        self.paseo.add_run(
            run_id="run_2", agent_id="agt_2", workspace_id="wks_2", run_status="succeeded",
            archived_at="2026-12-24T01:01:00+00:00", ended_at="2026-12-24T01:01:02+00:00",
        )

        def reject_first(fields):
            if fields["workspaceId"] == "wks_1":
                raise RequestError("Paseo 无法完成请求，请到原会话查看。")

        self.paseo.fail_on["workspace.recovery.restore.request"] = reject_first
        with self._connected(), redirect_stderr(io.StringIO()):
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res, [
            {"run_id": "run_1", "workspace_id": "wks_1", "outcome": "deferred"},
            {"run_id": "run_2", "workspace_id": "wks_2", "outcome": "restored"},
        ])
        self.assertEqual(self.paseo.restored, ["wks_2"])
        self.assertEqual(self._row("run_2")["status"], "restored")

    def test_normal_run_rearchived_shortly_after_end_is_dropped(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        # Normal run re-archived 19s after endedAt must not be restored.
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            ended_at="2026-12-24T01:01:00+00:00",
            archived_at="2026-12-24T01:01:19+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self.paseo.restored, [])
        self.assertIn("后来又归档", self._row()["detail"])

    def test_daemon_restart_grace_allows_archive_shortly_after_ended_at(self):
        self.paseo.add_run(run_status="running", workspace_name="工具动态 · 2026-12-24")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "failed", note="微信发送失败")

        self.paseo.add_run(
            run_status="failed",
            run_error="Daemon restarted before the scheduled run completed",
            workspace_name="工具动态 · 2026-12-24",
            started_at="2026-12-24T01:00:00+00:00",
            ended_at="2026-12-24T01:02:00+00:00",
            archived_at="2026-12-24T01:02:03+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self.paseo.titles, [("wks_1", "【失败·微信发送失败】工具动态 · 2026-12-24")])

    def test_lost_restore_confirmation_does_not_double_restore_after_rearchive(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )

        # Simulate Paseo executing restore, then connection drops before confirmation fetch.
        def drop_after_restore(_fields):
            self.paseo.restored.append("wks_1")
            self.paseo.agents["agt_1"]["agent"]["archivedAt"] = None
            self.paseo.recovery["wks_1"] = {
                "workspaceId": "wks_1", "kind": "unavailable", "reason": "workspace_not_archived",
            }
            raise Unavailable("Paseo 连接已断开，请到原会话查看。")

        self.paseo.fail_on["workspace.recovery.restore.request"] = drop_after_restore
        with self._connected(), redirect_stderr(io.StringIO()):
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "deferred")
        self.assertEqual(self._row()["status"], "restoring")
        self.assertEqual(self._row()["archive_stamp"], "2026-12-24T01:01:00+00:00")
        self.assertEqual(self.paseo.restored, ["wks_1"])

        # Human re-archives with a new archivedAt -> next sweep must drop, never double-restore.
        self.paseo.fail_on.clear()
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:05+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self.paseo.restored, ["wks_1"])
        self.assertIn("重新归档", self._row()["detail"])

    def test_lost_restore_confirmation_finalizes_when_workspace_is_open(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "failed", note="微信被拒")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )

        def drop_after_restore(_fields):
            self.paseo.restored.append("wks_1")
            self.paseo.agents["agt_1"]["agent"]["archivedAt"] = None
            self.paseo.recovery["wks_1"] = {
                "workspaceId": "wks_1", "kind": "unavailable", "reason": "workspace_not_archived",
            }
            raise Unavailable("Paseo 连接已断开，请到原会话查看。")

        self.paseo.fail_on["workspace.recovery.restore.request"] = drop_after_restore
        with self._connected(), redirect_stderr(io.StringIO()):
            schedule_guard.sweep(self.state, self.sock)

        self.paseo.fail_on.clear()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self.paseo.restored, ["wks_1"])
        self.assertEqual(self.paseo.titles, [("wks_1", "【失败·微信被拒】每日调研 · 2026-12-24")])
        self.assertEqual(self._row()["status"], "restored")

    def test_done_is_terminal_and_concurrent_overwrite_raises(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")
            schedule_guard.record_status(self.state, self.sock, "done", note="已完成")
            # Repeated done is idempotent.
            schedule_guard.record_status(self.state, self.sock, "done")
            self.assertEqual(self._row()["status"], "done")
            self.assertEqual(self._row()["note"], "已完成")
            # Cannot reopen done via register or fail.
            with self.assertRaisesRegex(Unavailable, "已标记完成"):
                schedule_guard.record_status(self.state, self.sock, "open")
            with self.assertRaisesRegex(Unavailable, "已标记完成"):
                schedule_guard.record_status(self.state, self.sock, "failed", note="后报错")

        # Concurrent status transition with BEGIN IMMEDIATE prevents another connection
        # from sneaking a write between SELECT and UPDATE.
        self.paseo.add_run(run_id="run_race", agent_id="agt_race", workspace_id="wks_race", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "agt_race", "PASEO_WORKSPACE_ID": "wks_race"}):
            schedule_guard.record_status(self.state, self.sock, "open")
            real_open = schedule_guard._open_db

            class ContendingConnection:
                def __init__(self, inner, db_path):
                    self._inner = inner
                    self._path = db_path

                @property
                def in_transaction(self):
                    return self._inner.in_transaction

                def close(self):
                    self._inner.close()

                def execute(self, sql, params=()):
                    if sql.strip().startswith("UPDATE runs"):
                        # Because BEGIN IMMEDIATE already holds the RESERVED write lock,
                        # a second connection attempting to write must fail with OperationalError.
                        other = sqlite3.connect(self._path, timeout=0.01, isolation_level=None)
                        try:
                            with self.assertRaises_locked(other):
                                other.execute("BEGIN IMMEDIATE")
                        finally:
                            other.close()
                    return self._inner.execute(sql, params)

                @contextmanager
                def assertRaises_locked(self, _other):
                    try:
                        yield
                    except sqlite3.OperationalError as err:
                        if "locked" not in str(err).lower():
                            raise
                        return
                    raise AssertionError("expected second writer to be blocked by BEGIN IMMEDIATE")

            @contextmanager
            def contending_open(path):
                with real_open(path) as db:
                    yield ContendingConnection(db, path / "runs.sqlite3")

            with patch.object(schedule_guard, "_open_db", side_effect=contending_open):
                schedule_guard.record_status(self.state, self.sock, "done")
        self.assertEqual(self._row("run_race")["status"], "done")

    def test_retry_of_restoring_row_rejected_reverts_so_manual_open_is_already_open(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open", note="原备注")
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        # Sweep 1: transport disconnect leaves row in 'restoring' without executing restore.
        self.paseo.fail_on["workspace.recovery.restore.request"] = Unavailable("连接断开")
        with self._connected(), redirect_stderr(io.StringIO()):
            schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(self._row()["status"], "restoring")

        # Sweep 2: explicit RequestError on retry must revert 'restoring' back to 'open'.
        self.paseo.fail_on["workspace.recovery.restore.request"] = RequestError("rejected")
        with self._connected(), redirect_stderr(io.StringIO()):
            schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(self._row()["status"], "open")
        self.assertEqual(self._row()["archive_stamp"], "")

        # Human manually reopens and renames workspace -> sweep marks already_open, never rewrites title.
        self.paseo.fail_on.clear()
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at=None,
            ended_at="2026-12-24T01:01:02+00:00",
            workspace_name="人工重命名",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "already_open")
        self.assertEqual(self._row()["status"], "already_open")
        self.assertEqual(self.paseo.titles, [])

    def test_persistent_head_of_line_timeout_and_dir_error_do_not_starve_later_runs(self):
        # 1. Persistent timeout on run_1 rotates run_1 behind run_2 on the next sweep.
        self.paseo.add_run(run_id="run_1", agent_id="agt_1", workspace_id="wks_1", run_status="running")
        self.paseo.add_run(run_id="run_2", agent_id="agt_2", workspace_id="wks_2", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "agt_1", "PASEO_WORKSPACE_ID": "wks_1"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        with self._connected({"PASEO_AGENT_ID": "agt_2", "PASEO_WORKSPACE_ID": "wks_2"}):
            schedule_guard.record_status(self.state, self.sock, "open")

        for rid, aid, wid in (("run_1", "agt_1", "wks_1"), ("run_2", "agt_2", "wks_2")):
            self.paseo.add_run(
                run_id=rid, agent_id=aid, workspace_id=wid, run_status="succeeded",
                started_at="2026-12-24T01:00:00+00:00",
                archived_at="2026-12-24T01:01:00+00:00",
                ended_at="2026-12-24T01:01:02+00:00",
            )

        def timeout_first(fields):
            if fields["workspaceId"] == "wks_1":
                raise Unavailable("等待超时")

        self.paseo.fail_on["workspace.recovery.restore.request"] = timeout_first
        with self._connected(), redirect_stderr(io.StringIO()):
            res1 = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res1, [{"run_id": "run_1", "workspace_id": "wks_1", "outcome": "deferred"}])

        # Sweep 2 processes run_2 first because run_1 rotated behind it.
        with self._connected(), redirect_stderr(io.StringIO()):
            res2 = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res2[0], {"run_id": "run_2", "workspace_id": "wks_2", "outcome": "restored"})
        self.assertEqual(self._row("run_2")["status"], "restored")

        # 2. Unreadable directory (PermissionError on is_dir) defers that run without blocking next run.
        self.paseo.fail_on.clear()
        self.paseo.add_run(run_id="run_3", agent_id="agt_3", workspace_id="wks_3", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "agt_3", "PASEO_WORKSPACE_ID": "wks_3"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.add_run(
            run_id="run_3", agent_id="agt_3", workspace_id="wks_3", run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        # Put run_1 ahead of run_3, and simulate PermissionError only when checking run_1's dir
        with sqlite3.connect(self.state / "runs.sqlite3") as db, db:
            db.execute("UPDATE runs SET directory=?, updated_at='2020-01-01T00:00:00+00:00' WHERE run_id='run_1'",
                       (str(self.tmp / "blocked"),))
        self.paseo.agents["agt_1"]["agent"]["cwd"] = str(self.tmp / "blocked")
        orig_is_dir = Path.is_dir

        def flaky_is_dir(p):
            if p == self.tmp / "blocked":
                raise PermissionError("permission denied")
            return orig_is_dir(p)

        with self._connected(), patch.object(Path, "is_dir", flaky_is_dir), redirect_stderr(io.StringIO()):
            res3 = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res3, [
            {"run_id": "run_1", "workspace_id": "wks_1", "outcome": "deferred"},
            {"run_id": "run_3", "workspace_id": "wks_3", "outcome": "restored"},
        ])
        self.assertEqual(self._row("run_3")["status"], "restored")

    def test_explicit_restore_rejection_reverts_restoring_so_manual_open_is_already_open(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        self.paseo.fail_on["workspace.recovery.restore.request"] = RequestError("rejected")
        with self._connected(), redirect_stderr(io.StringIO()):
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "deferred")
        # Must revert to 'open', NOT stay stuck in 'restoring'.
        self.assertEqual(self._row()["status"], "open")
        self.assertEqual(self._row()["archive_stamp"], "")

        # Human manually unarchives workspace -> next sweep marks already_open without rewriting title.
        self.paseo.fail_on.clear()
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at=None,
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "already_open")
        self.assertEqual(self._row()["status"], "already_open")
        self.assertEqual(self.paseo.titles, [])

    def test_title_timeout_persists_restored_and_does_not_starve_later_runs(self):
        self.paseo.add_run(run_id="run_1", agent_id="agt_1", workspace_id="wks_1", run_status="running")
        self.paseo.add_run(run_id="run_2", agent_id="agt_2", workspace_id="wks_2", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "agt_1", "PASEO_WORKSPACE_ID": "wks_1"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        with self._connected({"PASEO_AGENT_ID": "agt_2", "PASEO_WORKSPACE_ID": "wks_2"}):
            schedule_guard.record_status(self.state, self.sock, "open")

        for rid, aid, wid in (("run_1", "agt_1", "wks_1"), ("run_2", "agt_2", "wks_2")):
            self.paseo.add_run(
                run_id=rid, agent_id=aid, workspace_id=wid, run_status="succeeded",
                started_at="2026-12-24T01:00:00+00:00",
                archived_at="2026-12-24T01:01:00+00:00",
                ended_at="2026-12-24T01:01:02+00:00",
            )

        def timeout_first_title(fields):
            if fields["workspaceId"] == "wks_1":
                raise TimeoutError("timed out")

        self.paseo.fail_on["workspace.title.set.request"] = timeout_first_title
        err = io.StringIO()
        with self._connected(), redirect_stderr(err):
            # Sweep 1: run_1 is persisted as restored despite raw TimeoutError on title;
            # socket error breaks sweep 1 cleanly without falsely marking run_1 deferred.
            res1 = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res1, [{"run_id": "run_1", "workspace_id": "wks_1", "outcome": "restored"}])
        self.assertEqual(self._row("run_1")["status"], "restored")
        self.assertIn("标题未更新", self._row("run_1")["detail"])

        # Sweep 2: run_1 is already terminal so run_2 proceeds and is restored cleanly.
        with self._connected(), redirect_stderr(err):
            res2 = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res2, [{"run_id": "run_2", "workspace_id": "wks_2", "outcome": "restored"}])
        self.assertEqual(self._row("run_2")["status"], "restored")

    def test_title_update_rejection_keeps_restored_and_records_warning(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        self.paseo.title_accepted = False
        err = io.StringIO()
        with self._connected(), redirect_stderr(err):
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self._row()["status"], "restored")
        self.assertIn("标题未更新", self._row()["detail"])
        self.assertIn("failed to update title", err.getvalue())

    def test_transient_paseo_error_defers_instead_of_dropping(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:01+00:00",
        )
        self.paseo.fail_on["schedule/inspect"] = Unavailable("Paseo 连接已断开")
        with self._connected(), redirect_stderr(io.StringIO()):
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "deferred")
        self.assertEqual(self._row()["status"], "open")

        self.paseo.fail_on.clear()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self._row()["status"], "restored")

    def test_already_open_missing_dir_deleted_schedule_and_server_change(self):
        self.paseo.add_run(run_id="r_open", agent_id="a_open", workspace_id="w_open", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_open", "PASEO_WORKSPACE_ID": "w_open"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.add_run(run_id="r_open", agent_id="a_open", workspace_id="w_open", run_status="succeeded",
                           archived_at=None, ended_at="2026-12-24T01:01:00+00:00")
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "already_open")
        self.assertEqual(self._row("r_open")["status"], "already_open")

        self.paseo.add_run(run_id="r_dir", agent_id="a_dir", workspace_id="w_dir", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_dir", "PASEO_WORKSPACE_ID": "w_dir"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.add_run(run_id="r_dir", agent_id="a_dir", workspace_id="w_dir", run_status="succeeded",
                           archived_at="2026-12-24T01:01:00+00:00", ended_at="2026-12-24T01:01:01+00:00")
        self.workdir.rmdir()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self.paseo.restored, [])
        self.workdir.mkdir()

        self.paseo.add_run(run_id="r_del", agent_id="a_del", workspace_id="w_del", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_del", "PASEO_WORKSPACE_ID": "w_del"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.schedules.clear()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self._row("r_del")["detail"], "找不到原定时任务")

        self.paseo.add_run(run_id="r_srv", agent_id="a_srv", workspace_id="w_srv", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_srv", "PASEO_WORKSPACE_ID": "w_srv"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.server = "srv_other"
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self._row("r_srv")["detail"], "Paseo 身份已变化")

    def test_register_rejections_and_serve_interval_bounds(self):
        self.paseo.agents["agt_plain"] = {
            "agent": {"id": "agt_plain", "workspaceId": "wks_plain", "cwd": str(self.workdir),
                      "archivedAt": None, "labels": {}},
            "project": {"checkout": {"isPaseoOwnedWorktree": False}},
        }
        with self._connected({"PASEO_AGENT_ID": "agt_plain", "PASEO_WORKSPACE_ID": "wks_plain"}):
            with self.assertRaisesRegex(Unavailable, "定时任务会话"):
                schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(run_status="succeeded", ended_at="2026-12-24T01:01:00+00:00")
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "已结束"):
                schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(run_status="running", isolation="worktree", worktree=True)
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "worktree"):
                schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(run_status="running", archive_on_finish=False)
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "未开启完成后自动归档"):
                schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(run_status="running")
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "单行"):
                schedule_guard.record_status(self.state, self.sock, "open", note="line1\nline2")

        for bad in (float("nan"), float("inf"), float("-inf"), 0.5, 90000.0):
            with self.assertRaisesRegex(Unavailable, "轮询间隔"):
                schedule_guard.serve(self.state, self.sock, interval=bad)

    def test_state_permissions_and_duplicate_serve_lock(self):
        self.state.mkdir(mode=0o755)
        self.state.chmod(0o755)
        with self.assertRaisesRegex(Unavailable, "仅当前用户可访问"):
            schedule_guard.list_runs(self.state)
        self.state.chmod(0o700)

        with schedule_guard._file_lock(self.state, "serve.lock", nonblocking=True):
            with self.assertRaisesRegex(Unavailable, "另一个 schedule-guard"):
                schedule_guard.serve(self.state, self.sock, interval=1.0)

    def test_prune_old_terminal_rows(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "done")
        old_stamp = (datetime.now(timezone.utc) - timedelta(days=91)).isoformat()
        with sqlite3.connect(self.state / "runs.sqlite3") as db, db:
            db.execute("UPDATE runs SET updated_at=? WHERE run_id='run_1'", (old_stamp,))
        self.assertEqual(schedule_guard.sweep(self.state, self.sock), [])
        self.assertIsNone(self._row("run_1"))

    def test_cli_status_and_sweep(self):
        parser = argparse.ArgumentParser()
        sub = parser.add_subparsers(dest="group", required=True)
        schedule_guard.configure(sub)

        self.paseo.add_run(run_status="running")
        with self._connected():
            out = io.StringIO()
            with redirect_stdout(out):
                rc = schedule_guard.run(parser.parse_args([
                    "schedule-guard", "register", "--note", "早报",
                    "--state", str(self.state), "--paseo", str(self.sock),
                ]))
            self.assertEqual(rc, 0)
            self.assertIn("run_1", out.getvalue())

            out = io.StringIO()
            with redirect_stdout(out):
                rc = schedule_guard.run(parser.parse_args([
                    "schedule-guard", "status", "--state", str(self.state),
                ]))
            self.assertEqual(rc, 0)
            self.assertIn("open\t", out.getvalue())
            self.assertIn("note=早报", out.getvalue())

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T01:01:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            out = io.StringIO()
            with redirect_stdout(out):
                rc = schedule_guard.run(parser.parse_args([
                    "schedule-guard", "sweep", "--state", str(self.state), "--paseo", str(self.sock),
                ]))
            self.assertEqual(rc, 0)
            self.assertIn("restored\trun=run_1\tworkspace=wks_1", out.getvalue())


if __name__ == "__main__":
    unittest.main()
