"""Reopen auto-archived Paseo scheduled runs that were not marked done."""

from contextlib import closing, contextmanager
from datetime import datetime, timedelta, timezone
import fcntl
import math
import os
from pathlib import Path
import signal
import sqlite3
import stat
import sys
import threading

from pylon.agent_connect.paseo import BEIJING, RequestError, Target, Unavailable, connect, local_time


DEFAULT_PASEO_SOCKET = Path("/run/box/paseo.sock")
DEFAULT_STATE_DIR = Path.home() / ".local/state/pylon/schedule-guard"
DEFAULT_INTERVAL = 60.0
MAX_INTERVAL = 86400.0
RESTART_ARCHIVE_GRACE = timedelta(seconds=60)
RETENTION = timedelta(days=90)
MAX_NOTE = 80
MAX_TITLE = 64
MAX_TITLE_NOTE = 20

ACTIVE_STATUSES = ("open", "failed", "restoring")
MUTABLE_STATUSES = ("open", "failed")
TERMINAL_STATUSES = ("done", "restored", "already_open", "dropped")


def _now_utc() -> datetime:
    return datetime.now(timezone.utc)


def _private_directory(path: Path) -> None:
    path.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = path.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
        raise Unavailable("请使用仅当前用户可访问的专用状态目录。")


def _validate_note(note: str | None) -> str | None:
    if note is None:
        return None
    cleaned = note.strip()
    if not cleaned:
        return ""
    if len(cleaned) > MAX_NOTE or not cleaned.isprintable() or any(c in cleaned for c in "\r\n\t"):
        raise Unavailable(f"备注须为不超过 {MAX_NOTE} 字的单行可打印文字。")
    return cleaned


@contextmanager
def _immediate_tx(db: sqlite3.Connection):
    db.execute("BEGIN IMMEDIATE")
    try:
        yield
    except BaseException:
        if db.in_transaction:
            db.execute("ROLLBACK")
        raise
    else:
        if db.in_transaction:
            db.execute("COMMIT")


def _open_db(state_dir: Path):
    _private_directory(state_dir)
    db_path = state_dir / "runs.sqlite3"
    if db_path.is_symlink():
        raise Unavailable("状态数据库不能是符号链接。")
    db = sqlite3.connect(db_path, timeout=10.0, isolation_level=None)
    db.row_factory = sqlite3.Row
    db.execute("PRAGMA busy_timeout = 10000")
    with _immediate_tx(db):
        db.execute("""
            CREATE TABLE IF NOT EXISTS runs (
                run_id TEXT PRIMARY KEY,
                server TEXT NOT NULL,
                schedule_id TEXT NOT NULL,
                schedule_name TEXT NOT NULL,
                workspace_id TEXT NOT NULL,
                agent_id TEXT NOT NULL,
                directory TEXT NOT NULL,
                status TEXT NOT NULL,
                note TEXT NOT NULL DEFAULT '',
                detail TEXT NOT NULL DEFAULT '',
                archive_stamp TEXT NOT NULL DEFAULT '',
                created_at TEXT NOT NULL,
                updated_at TEXT NOT NULL
            )
        """)
        columns = {row["name"] for row in db.execute("PRAGMA table_info(runs)").fetchall()}
        if "archive_stamp" not in columns:
            db.execute("ALTER TABLE runs ADD COLUMN archive_stamp TEXT NOT NULL DEFAULT ''")
        db.execute("DROP INDEX IF EXISTS runs_pending")
        db.execute(
            "CREATE INDEX IF NOT EXISTS runs_active ON runs(status, updated_at) "
            "WHERE status IN ('open', 'failed', 'restoring')"
        )
    return closing(db)


@contextmanager
def _file_lock(state_dir: Path, name: str, *, nonblocking: bool = False):
    _private_directory(state_dir)
    path = state_dir / name
    if path.is_symlink():
        raise Unavailable(f"锁文件不能是符号链接：{name}。")
    flags = fcntl.LOCK_EX | (fcntl.LOCK_NB if nonblocking else 0)
    fd = os.open(path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
    with os.fdopen(fd, "a+") as handle:
        try:
            fcntl.flock(handle.fileno(), flags)
        except BlockingIOError:
            raise Unavailable("已有另一个 schedule-guard 进程正在运行。") from None
        try:
            yield
        finally:
            fcntl.flock(handle.fileno(), fcntl.LOCK_UN)


def _current_scheduled_run(client):
    """Validate that the caller is an active local auto-archived new-agent schedule run."""
    agent_id = os.getenv("PASEO_AGENT_ID")
    workspace_id = os.getenv("PASEO_WORKSPACE_ID")
    target, row, project = client.identify(agent_id, workspace_id)
    if row.get("archivedAt"):
        raise Unavailable("当前会话已归档。")
    if not target.schedule or not target.run:
        raise Unavailable("请仅在 Paseo 定时任务会话中使用 schedule-guard。")
    record, run = client.scheduled_run(target)
    if run.get("status") != "running":
        raise Unavailable("当前定时运行已结束，不能再修改登记状态。")
    config = record["target"].get("config", {})
    if record["target"].get("type") != "new-agent":
        raise Unavailable("只支持每次新建会话的定时任务。")
    if (config.get("isolation", "local") != "local"
            or config.get("cwd") != target.directory
            or project.get("checkout", {}).get("isPaseoOwnedWorktree") is not False):
        raise Unavailable("只支持本地目录工作区的定时任务，不支持 worktree。")
    if config.get("archiveOnFinish", True) is not True:
        raise Unavailable("该定时任务未开启完成后自动归档，无需注册。")
    schedule_name = record.get("name") or ""
    return target, schedule_name


def record_status(state_dir: Path, paseo_socket: Path, status: str, *, note: str | None = None) -> dict:
    if status not in (*MUTABLE_STATUSES, "done"):
        raise Unavailable("无效的状态值。")
    cleaned_note = _validate_note(note)
    with connect(paseo_socket) as client:
        target, schedule_name = _current_scheduled_run(client)
    stamp = _now_utc().isoformat()
    with _open_db(state_dir) as db, _immediate_tx(db):
        existing = db.execute("SELECT status, note FROM runs WHERE run_id=?", (target.run,)).fetchone()
        final_note = (
            cleaned_note if cleaned_note is not None
            else (existing["note"] if existing else "")
        )
        if existing:
            cur_status = existing["status"]
            if cur_status == "done":
                if status != "done":
                    raise Unavailable("当前定时运行已标记完成，不能重新登记或标为失败。")
                cursor = db.execute(
                    "UPDATE runs SET note=?, updated_at=? WHERE run_id=? AND status='done'",
                    (final_note, stamp, target.run),
                )
            elif cur_status in MUTABLE_STATUSES:
                cursor = db.execute(
                    """
                    UPDATE runs
                    SET server=?, schedule_id=?, schedule_name=?, workspace_id=?, agent_id=?,
                        directory=?, status=?, note=?, detail='', updated_at=?
                    WHERE run_id=? AND status IN ('open', 'failed')
                    """,
                    (target.server, target.schedule, schedule_name, target.workspace, target.agent,
                     target.directory, status, final_note, stamp, target.run),
                )
            else:
                raise Unavailable("当前定时运行已进入恢复或终态，不能再修改登记状态。")
            if cursor.rowcount != 1:
                raise Unavailable("当前定时运行状态已并发变化，请核对 schedule-guard status。")
        else:
            db.execute(
                """
                INSERT INTO runs (
                    run_id, server, schedule_id, schedule_name, workspace_id, agent_id,
                    directory, status, note, detail, archive_stamp, created_at, updated_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, '', '', ?, ?)
                """,
                (target.run, target.server, target.schedule, schedule_name, target.workspace,
                 target.agent, target.directory, status, final_note, stamp, stamp),
            )
    return {
        "run_id": target.run,
        "schedule_id": target.schedule,
        "workspace_id": target.workspace,
        "status": status,
        "note": final_note,
    }


def _build_restored_title(
    *,
    row_status: str,
    run_status: str,
    schedule_name: str,
    started_at: str,
    workspace_name: str,
    project_name: str,
    note: str,
) -> str | None:
    base = (workspace_name or "").strip()
    if not base or (schedule_name and base == (project_name or "").strip()):
        try:
            day = local_time(started_at).date()
        except Unavailable:
            day = _now_utc().astimezone(BEIJING).date()
        base = f"{schedule_name or '定时任务'} · {day}"
    if base.startswith(("【未完成", "【失败")):
        return None
    label = "失败" if row_status == "failed" or run_status == "failed" else "未完成"
    if note and note not in base:
        short_note = note[:MAX_TITLE_NOTE] + "…" if len(note) > MAX_TITLE_NOTE else note
        prefix = f"【{label}·{short_note}】"
    else:
        prefix = f"【{label}】"
    return (prefix + base)[:MAX_TITLE]


def _update_row(db, run_id: str, status: str, detail: str, *, expected_statuses=ACTIVE_STATUSES) -> bool:
    stamp = _now_utc().isoformat()
    placeholders = ",".join("?" for _ in expected_statuses)
    with _immediate_tx(db):
        cursor = db.execute(
            f"UPDATE runs SET status=?, detail=?, updated_at=? "
            f"WHERE run_id=? AND status IN ({placeholders})",
            (status, detail, stamp, run_id, *expected_statuses),
        )
    return cursor.rowcount > 0


def _touch_deferred(db, run_id: str) -> None:
    """Advance updated_at so a repeatedly failing head-of-line run rotates behind other pending runs."""
    stamp = _now_utc().isoformat()
    with _immediate_tx(db):
        db.execute(
            "UPDATE runs SET updated_at=? WHERE run_id=? AND status IN ('open', 'failed', 'restoring')",
            (stamp, run_id),
        )


def _claim_restoring(db, run_id: str, archive_stamp: str) -> tuple[str, str] | None:
    """Atomically claim an open/failed row as restoring and return its latest (status, note)."""
    stamp = _now_utc().isoformat()
    with _immediate_tx(db):
        row = db.execute("SELECT status, note FROM runs WHERE run_id=?", (run_id,)).fetchone()
        if not row or row["status"] not in MUTABLE_STATUSES:
            return None
        origin_status = row["status"]
        note = row["note"]
        cursor = db.execute(
            """
            UPDATE runs
            SET status='restoring', archive_stamp=?, detail=?, updated_at=?
            WHERE run_id=? AND status=?
            """,
            (archive_stamp, origin_status, stamp, run_id, origin_status),
        )
        if cursor.rowcount != 1:
            return None
        return origin_status, note


def _revert_restoring(db, run_id: str, origin_status: str) -> None:
    """Revert restoring back to origin_status when Paseo explicitly rejects restore."""
    stamp = _now_utc().isoformat()
    with _immediate_tx(db):
        db.execute(
            """
            UPDATE runs
            SET status=?, archive_stamp='', detail='', updated_at=?
            WHERE run_id=? AND status='restoring'
            """,
            (origin_status, stamp, run_id),
        )


def _prune_old(db) -> None:
    cutoff = (_now_utc() - RETENTION).isoformat()
    with _immediate_tx(db):
        db.execute(
            "DELETE FROM runs WHERE status IN ('done', 'restored', 'already_open', 'dropped') "
            "AND updated_at < ?",
            (cutoff,),
        )


def _is_daemon_restart_failure(run: dict) -> bool:
    error = run.get("error")
    return run.get("status") == "failed" and isinstance(error, str) and error.startswith("Daemon restarted")


def _apply_restored_title(
    client,
    *,
    workspace_id: str,
    origin_status: str,
    run_status: str,
    schedule_name: str,
    started_at: str,
    project: dict,
    note: str,
) -> tuple[bool, bool]:
    """Best-effort title update. Returns (title_ok, transport_broken)."""
    title = _build_restored_title(
        row_status=origin_status,
        run_status=run_status,
        schedule_name=schedule_name,
        started_at=started_at,
        workspace_name=project.get("workspaceName", ""),
        project_name=project.get("projectName", ""),
        note=note,
    )
    if not title:
        return True, False
    transport_broken = False
    try:
        res = client.call("workspace.title.set.request", workspaceId=workspace_id, title=title)
        if res.get("accepted") is True and res.get("workspaceId") == workspace_id:
            return True, False
    except RequestError:
        pass
    except (Unavailable, OSError, ValueError, KeyError, TypeError):
        transport_broken = True
    print(
        f"schedule-guard: restored workspace {workspace_id} but failed to update title",
        file=sys.stderr,
        flush=True,
    )
    return False, transport_broken


def _process_one(client, db, run_id: str, known_schedules: set[str]) -> str:
    entry = db.execute("SELECT * FROM runs WHERE run_id=?", (run_id,)).fetchone()
    if not entry or entry["status"] not in ACTIVE_STATUSES:
        return "skipped"

    target = Target(
        server=entry["server"],
        workspace=entry["workspace_id"],
        agent=entry["agent_id"],
        directory=entry["directory"],
        schedule=entry["schedule_id"],
        run=run_id,
    )
    if target.server != client.server:
        _update_row(db, run_id, "dropped", "Paseo 身份已变化")
        return "dropped"

    if target.schedule not in known_schedules:
        _update_row(db, run_id, "dropped", "找不到原定时任务")
        return "dropped"

    record = client.call("schedule/inspect", scheduleId=target.schedule).get("schedule")
    if not record or record.get("id") != target.schedule:
        _update_row(db, run_id, "dropped", "找不到原定时任务")
        return "dropped"

    run = next((r for r in record.get("runs", ()) if r.get("id") == target.run), None)
    if not run or run.get("agentId") != target.agent or run.get("workspaceId") != target.workspace:
        _update_row(db, run_id, "dropped", "原运行记录已失效")
        return "dropped"

    run_status = run.get("status")
    if run_status == "running":
        return "running"

    # Re-read the row now that the run has finished so a late `done` or `fail --note`
    # recorded before run completion is never overwritten by a stale sweep snapshot.
    entry = db.execute("SELECT * FROM runs WHERE run_id=?", (run_id,)).fetchone()
    if not entry or entry["status"] not in ACTIVE_STATUSES:
        return "skipped"

    data = client.call("fetch_agent_request", agentId=target.agent)
    agent_row = data.get("agent")
    project = data.get("project") or {}
    if not agent_row or agent_row.get("id") != target.agent or agent_row.get("workspaceId") != target.workspace:
        _update_row(db, run_id, "dropped", "原会话已不存在或工作区不匹配")
        return "dropped"

    labels = agent_row.get("labels") or {}
    current = Target(
        client.server,
        target.workspace,
        target.agent,
        agent_row["cwd"],
        labels.get("paseo.schedule-id"),
        labels.get("paseo.schedule-run"),
    )
    try:
        dir_ok = Path(target.directory).is_dir()
    except OSError as error:
        raise RequestError(f"无法检查工作目录：{error}") from None
    if current != target or not dir_ok:
        _update_row(db, run_id, "dropped", "原会话或工作目录已改变")
        return "dropped"

    recovery = client.call("workspace.recovery.inspect.request", workspaceId=target.workspace)["state"]
    if recovery.get("workspaceId") != target.workspace:
        _update_row(db, run_id, "dropped", "工作区不匹配")
        return "dropped"

    archived = agent_row.get("archivedAt")
    if recovery.get("reason") == "workspace_not_archived":
        if not archived:
            if entry["status"] == "restoring":
                origin_status = entry["detail"] if entry["detail"] in MUTABLE_STATUSES else "open"
                _update_row(
                    db, run_id, "restored",
                    f"已自动取消归档（原状态：{origin_status}/{run_status}）",
                    expected_statuses=("restoring",),
                )
                title_ok, transport_broken = _apply_restored_title(
                    client,
                    workspace_id=target.workspace,
                    origin_status=origin_status,
                    run_status=run_status,
                    schedule_name=record.get("name") or entry["schedule_name"],
                    started_at=run.get("startedAt") or "",
                    project=project,
                    note=entry["note"],
                )
                if not title_ok:
                    _update_row(
                        db, run_id, "restored",
                        f"已自动取消归档（原状态：{origin_status}/{run_status}，标题未更新）",
                        expected_statuses=("restored",),
                    )
                if transport_broken:
                    return "restored_disconnected"
                return "restored"
            _update_row(db, run_id, "already_open", "工作区当前未归档")
            return "already_open"
        _update_row(db, run_id, "dropped", "工作区未归档但会话已单独归档")
        return "dropped"

    # If a previous restore attempt lost confirmation after Paseo executed it, and the
    # human already re-archived the workspace, archivedAt will differ from archive_stamp.
    if entry["status"] == "restoring":
        if not entry["archive_stamp"] or archived != entry["archive_stamp"]:
            _update_row(
                db, run_id, "dropped", "恢复确认中断后工作区已被重新归档",
                expected_statuses=("restoring",),
            )
            return "dropped"

    config = record["target"].get("config", {})
    ended_at = run.get("endedAt")
    started_at = run.get("startedAt")
    if (
        not archived
        or recovery.get("kind") != "recoverable"
        or recovery.get("action") != "unarchive"
        or record["target"].get("type") != "new-agent"
        or config.get("isolation", "local") != "local"
        or config.get("archiveOnFinish", True) is not True
        or config.get("cwd") != target.directory
        or project.get("checkout", {}).get("isPaseoOwnedWorktree") is not False
        or run_status not in ("succeeded", "failed")
        or not started_at
        or not ended_at
    ):
        _update_row(db, run_id, "dropped", "非自动归档或无法直接取消归档")
        return "dropped"

    try:
        archived_dt = local_time(archived)
        started_dt = local_time(started_at)
        ended_dt = local_time(ended_at)
    except Unavailable:
        _update_row(db, run_id, "dropped", "归档或运行时间缺少时区")
        return "dropped"

    # Normal runs archive in Paseo's finally block before endedAt is recorded.
    # Only daemon-restart interruptions record endedAt before archiving.
    upper_bound = ended_dt + RESTART_ARCHIVE_GRACE if _is_daemon_restart_failure(run) else ended_dt
    if not (started_dt <= archived_dt <= upper_bound):
        _update_row(db, run_id, "dropped", "非自动归档或会话后来又归档了")
        return "dropped"

    if entry["status"] == "restoring":
        origin_status = entry["detail"] if entry["detail"] in MUTABLE_STATUSES else "open"
        note = entry["note"]
    else:
        claimed = _claim_restoring(db, run_id, archived)
        if claimed is None:
            return "skipped"
        origin_status, note = claimed

    try:
        result = client.call("workspace.recovery.restore.request", workspaceId=target.workspace)
    except RequestError:
        _revert_restoring(db, run_id, origin_status)
        raise
    if result.get("accepted") is not True or result.get("workspaceId") != target.workspace:
        _revert_restoring(db, run_id, origin_status)
        raise RequestError("Paseo 未确认原会话恢复。")

    current, agent_row, restored_project = client.identify(target.agent, target.workspace)
    if current != target or agent_row.get("archivedAt"):
        raise RequestError("Paseo 未确认原会话恢复。")

    # Persist restored before attempting the best-effort title RPC so a title timeout
    # or disconnect can never leave a confirmed restore stuck in 'restoring'.
    _update_row(
        db, run_id, "restored",
        f"已自动取消归档（原状态：{origin_status}/{run_status}）",
        expected_statuses=("restoring",),
    )

    title_ok, transport_broken = _apply_restored_title(
        client,
        workspace_id=target.workspace,
        origin_status=origin_status,
        run_status=run_status,
        schedule_name=record.get("name") or entry["schedule_name"],
        started_at=started_at,
        project=restored_project or project,
        note=note,
    )
    if not title_ok:
        _update_row(
            db, run_id, "restored",
            f"已自动取消归档（原状态：{origin_status}/{run_status}，标题未更新）",
            expected_statuses=("restored",),
        )
    if transport_broken:
        return "restored_disconnected"
    return "restored"


def sweep(state_dir: Path, paseo_socket: Path) -> list[dict]:
    """Inspect unfinished registered runs once and unarchive eligible finished ones."""
    results = []
    with _file_lock(state_dir, "sweep.lock"), _open_db(state_dir) as db:
        _prune_old(db)
        pending = db.execute(
            "SELECT run_id, workspace_id FROM runs WHERE status IN ('open', 'failed', 'restoring') "
            "ORDER BY updated_at ASC, created_at ASC"
        ).fetchall()
        if not pending:
            return results
        with connect(paseo_socket) as client:
            known_schedules = {
                s["id"] for s in client.call("schedule/list").get("schedules", ())
                if isinstance(s, dict) and s.get("id")
            }
            for entry in pending:
                run_id = entry["run_id"]
                workspace_id = entry["workspace_id"]
                try:
                    outcome = _process_one(client, db, run_id, known_schedules)
                    if outcome == "restored_disconnected":
                        results.append({
                            "run_id": run_id,
                            "workspace_id": workspace_id,
                            "outcome": "restored",
                        })
                        break
                    if outcome != "skipped":
                        results.append({
                            "run_id": run_id,
                            "workspace_id": workspace_id,
                            "outcome": outcome,
                        })
                except RequestError as error:
                    _touch_deferred(db, run_id)
                    print(
                        f"schedule-guard: run {run_id} deferred (rpc): {error}",
                        file=sys.stderr,
                        flush=True,
                    )
                    results.append({
                        "run_id": run_id,
                        "workspace_id": workspace_id,
                        "outcome": "deferred",
                    })
                    # Connection is still alive; continue to remaining runs so one bad
                    # workspace cannot starve all subsequent runs.
                    continue
                except Unavailable as error:
                    _touch_deferred(db, run_id)
                    print(
                        f"schedule-guard: run {run_id} deferred: {error}",
                        file=sys.stderr,
                        flush=True,
                    )
                    results.append({
                        "run_id": run_id,
                        "workspace_id": workspace_id,
                        "outcome": "deferred",
                    })
                    break
    return results


def list_runs(state_dir: Path, *, include_all: bool = False) -> list[dict]:
    with _open_db(state_dir) as db:
        if include_all:
            rows = db.execute("SELECT * FROM runs ORDER BY updated_at DESC").fetchall()
        else:
            rows = db.execute(
                "SELECT * FROM runs ORDER BY "
                "CASE WHEN status IN ('open', 'failed', 'restoring') THEN 0 ELSE 1 END, "
                "updated_at DESC LIMIT 20"
            ).fetchall()
    return [dict(row) for row in rows]


def serve(state_dir: Path, paseo_socket: Path, *, interval: float = DEFAULT_INTERVAL) -> int:
    if not math.isfinite(interval) or interval < 1.0 or interval > MAX_INTERVAL:
        raise Unavailable(f"轮询间隔须在 1 到 {int(MAX_INTERVAL)} 秒之间。")
    stop = threading.Event()

    def _handle_signal(signum, frame):
        stop.set()

    previous_term = signal.signal(signal.SIGTERM, _handle_signal)
    previous_int = signal.signal(signal.SIGINT, _handle_signal)
    try:
        with _file_lock(state_dir, "serve.lock", nonblocking=True):
            while not stop.is_set():
                try:
                    for item in sweep(state_dir, paseo_socket):
                        if item["outcome"] in ("restored", "already_open", "dropped"):
                            print(
                                f"schedule-guard: {item['outcome']} run={item['run_id']} "
                                f"workspace={item['workspace_id']}",
                                file=sys.stderr,
                                flush=True,
                            )
                except (Unavailable, OSError, sqlite3.Error) as error:
                    print(f"schedule-guard: sweep failed: {error}", file=sys.stderr, flush=True)
                stop.wait(interval)
    finally:
        signal.signal(signal.SIGTERM, previous_term)
        signal.signal(signal.SIGINT, previous_int)
    return 0


def configure(commands) -> None:
    parser = commands.add_parser(
        "schedule-guard",
        help="register scheduled Paseo runs and reopen unfinished ones after auto-archive",
    )
    parser.set_defaults(run=run)
    actions = parser.add_subparsers(dest="action", required=True)

    register_cmd = actions.add_parser("register", help="register the current scheduled run as open")
    register_cmd.add_argument("--note", default=None, help="short single-line context note")

    done_cmd = actions.add_parser("done", help="mark the current scheduled run completed")
    done_cmd.add_argument("--note", default=None, help="optional single-line completion note")

    fail_cmd = actions.add_parser("fail", help="mark the current scheduled run failed so it will be reopened")
    fail_cmd.add_argument("--note", default=None, help="short single-line failure reason")

    status_cmd = actions.add_parser("status", help="list tracked scheduled runs")
    status_cmd.add_argument("--all", action="store_true", help="show all retained runs")

    sweep_cmd = actions.add_parser("sweep", help="run one recovery check across pending runs")

    serve_cmd = actions.add_parser("serve", help="run the in-box recovery loop in the foreground")
    serve_cmd.add_argument("--interval", type=float, default=DEFAULT_INTERVAL, metavar="SECONDS")

    for action in (register_cmd, done_cmd, fail_cmd, status_cmd, sweep_cmd, serve_cmd):
        action.add_argument("--state", type=Path, default=DEFAULT_STATE_DIR)
    for action in (register_cmd, done_cmd, fail_cmd, sweep_cmd, serve_cmd):
        action.add_argument("--paseo", type=Path, default=DEFAULT_PASEO_SOCKET)


def run(args) -> int:
    os.umask(0o077)
    try:
        if args.action == "register":
            info = record_status(args.state, args.paseo, "open", note=args.note)
            print(f"已登记定时运行（run={info['run_id']}），未标记完成将在归档后自动恢复。")
        elif args.action == "done":
            info = record_status(args.state, args.paseo, "done", note=args.note)
            print(f"已标记定时运行完成（run={info['run_id']}），结束后将按默认规则归档。")
        elif args.action == "fail":
            info = record_status(args.state, args.paseo, "failed", note=args.note)
            print(f"已标记定时运行失败（run={info['run_id']}），结束后将自动取消归档。")
        elif args.action == "status":
            rows = list_runs(args.state, include_all=args.all)
            if not rows:
                print("没有登记的定时运行。")
            for row in rows:
                stamp = local_time(row["updated_at"]).strftime("%Y-%m-%d %H:%M:%S")
                name = row["schedule_name"] or row["schedule_id"]
                note = f"\tnote={row['note']}" if row["note"] else ""
                detail = f"\t{row['detail']}" if row["detail"] else ""
                print(
                    f"{row['status']}\t{stamp}\t{name}\t{row['run_id']}\t"
                    f"{row['workspace_id']}{note}{detail}"
                )
        elif args.action == "sweep":
            results = sweep(args.state, args.paseo)
            if not results:
                print("没有待检查的定时运行。")
            for item in results:
                print(f"{item['outcome']}\trun={item['run_id']}\tworkspace={item['workspace_id']}")
        elif args.action == "serve":
            return serve(args.state, args.paseo, interval=args.interval)
    except KeyboardInterrupt:
        return 130
    except Unavailable as error:
        print(error, file=sys.stderr)
        return 1
    except (OSError, sqlite3.Error, ValueError):
        print("无法确认定时任务守卫状态，请检查程序、目录、锁和 Paseo 连接。", file=sys.stderr)
        return 1
    return 0
