"""Unit tests for pylon.schedule_guard."""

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
from pylon.agent_connect.paseo import Target, Unavailable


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

    def add_run(
        self,
        *,
        schedule_id="sched_1",
        schedule_name="每日调研",
        run_id="run_1",
        workspace_id="wks_1",
        agent_id="agt_1",
        run_status="running",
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
        if method in self.fail_on:
            raise self.fail_on[method]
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
            # Running run is left open on sweep
            self.assertEqual(schedule_guard.sweep(self.state, self.sock), [
                {"run_id": "run_1", "workspace_id": "wks_1", "outcome": "running"},
            ])
            # Mark done preserves existing note when omitted
            schedule_guard.record_status(self.state, self.sock, "done")
            self.assertEqual(self._row()["status"], "done")
            self.assertEqual(self._row()["note"], "每日调研")

        # Even after Paseo archives it, sweep has no pending rows and does not connect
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

        # Human re-archives later: subsequent sweep never restores a second time
        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            archived_at="2026-12-24T02:00:00+00:00",
            ended_at="2026-12-24T01:01:02+00:00",
        )
        with self._connected():
            self.assertEqual(schedule_guard.sweep(self.state, self.sock), [])
        self.assertEqual(self.paseo.restored, ["wks_1"])

    def test_explicit_fail_with_note_and_daemon_restart_grace(self):
        self.paseo.add_run(run_status="running", workspace_name="工具动态 · 2026-12-24")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "failed", note="微信发送失败")

        # Simulate daemon restart archiving 3 seconds after endedAt
        self.paseo.add_run(
            run_status="failed",
            workspace_name="工具动态 · 2026-12-24",
            started_at="2026-12-24T01:00:00+00:00",
            ended_at="2026-12-24T01:02:00+00:00",
            archived_at="2026-12-24T01:02:03+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self.paseo.titles, [("wks_1", "【失败·微信发送失败】工具动态 · 2026-12-24")])

    def test_manual_rearchive_past_grace_is_dropped(self):
        self.paseo.add_run(run_status="running")
        with self._connected():
            schedule_guard.record_status(self.state, self.sock, "open")

        self.paseo.add_run(
            run_status="succeeded",
            started_at="2026-12-24T01:00:00+00:00",
            ended_at="2026-12-24T01:01:00+00:00",
            archived_at="2026-12-24T01:05:00+00:00",
        )
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self.paseo.restored, [])
        self.assertIn("后来又归档", self._row()["detail"])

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

        # Next sweep succeeds once Paseo recovers
        self.paseo.fail_on.clear()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "restored")
        self.assertEqual(self._row()["status"], "restored")

    def test_already_open_missing_dir_deleted_schedule_and_server_change(self):
        # Already open
        self.paseo.add_run(run_id="r_open", agent_id="a_open", workspace_id="w_open", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_open", "PASEO_WORKSPACE_ID": "w_open"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.add_run(run_id="r_open", agent_id="a_open", workspace_id="w_open", run_status="succeeded",
                           archived_at=None, ended_at="2026-12-24T01:01:00+00:00")
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "already_open")
        self.assertEqual(self._row("r_open")["status"], "already_open")

        # Missing directory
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

        # Deleted schedule
        self.paseo.add_run(run_id="r_del", agent_id="a_del", workspace_id="w_del", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_del", "PASEO_WORKSPACE_ID": "w_del"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.schedules.clear()
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self._row("r_del")["detail"], "找不到原定时任务")

        # Server identity changed
        self.paseo.add_run(run_id="r_srv", agent_id="a_srv", workspace_id="w_srv", run_status="running")
        with self._connected({"PASEO_AGENT_ID": "a_srv", "PASEO_WORKSPACE_ID": "w_srv"}):
            schedule_guard.record_status(self.state, self.sock, "open")
        self.paseo.server = "srv_other"
        with self._connected():
            res = schedule_guard.sweep(self.state, self.sock)
        self.assertEqual(res[0]["outcome"], "dropped")
        self.assertEqual(self._row("r_srv")["detail"], "Paseo 身份已变化")

    def test_register_rejections(self):
        # Non-scheduled session
        self.paseo.agents["agt_plain"] = {
            "agent": {"id": "agt_plain", "workspaceId": "wks_plain", "cwd": str(self.workdir),
                      "archivedAt": None, "labels": {}},
            "project": {"checkout": {"isPaseoOwnedWorktree": False}},
        }
        with self._connected({"PASEO_AGENT_ID": "agt_plain", "PASEO_WORKSPACE_ID": "wks_plain"}):
            with self.assertRaisesRegex(Unavailable, "定时任务会话"):
                schedule_guard.record_status(self.state, self.sock, "open")

        # Finished run
        self.paseo.add_run(run_status="succeeded", ended_at="2026-12-24T01:01:00+00:00")
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "已结束"):
                schedule_guard.record_status(self.state, self.sock, "open")

        # Worktree isolation
        self.paseo.add_run(run_status="running", isolation="worktree", worktree=True)
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "worktree"):
                schedule_guard.record_status(self.state, self.sock, "open")

        # archiveOnFinish disabled
        self.paseo.add_run(run_status="running", archive_on_finish=False)
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "未开启完成后自动归档"):
                schedule_guard.record_status(self.state, self.sock, "open")

        # Invalid note
        self.paseo.add_run(run_status="running")
        with self._connected():
            with self.assertRaisesRegex(Unavailable, "单行"):
                schedule_guard.record_status(self.state, self.sock, "open", note="line1\nline2")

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
        import argparse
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


if __name__ == "__main__":
    unittest.main()
