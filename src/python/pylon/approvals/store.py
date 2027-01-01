"""Durable SQLite queue and atomic state machine for approval requests."""

from contextlib import contextmanager
from datetime import timedelta
import fcntl
import os
from pathlib import Path
import secrets
import sqlite3

from pylon.approvals.protocol import (
    ALL_STATUSES,
    ApprovalError,
    DEFAULT_MAX_PENDING_PER_BOX,
    DEFAULT_TTL_SECONDS,
    format_iso,
    parse_iso,
    utc_now,
)
from pylon.box.config import ensure_private_dir


SCHEMA = """
CREATE TABLE IF NOT EXISTS requests (
    id TEXT PRIMARY KEY,
    kind TEXT NOT NULL,
    status TEXT NOT NULL,
    host_label TEXT NOT NULL,
    source_box TEXT NOT NULL,
    target_box TEXT,
    title TEXT NOT NULL,
    summary TEXT NOT NULL,
    cwd TEXT,
    project TEXT,
    prompt TEXT,
    external_url TEXT,
    created_at TEXT NOT NULL,
    expires_at TEXT NOT NULL,
    decided_at TEXT,
    decision_note TEXT,
    result_workspace_id TEXT,
    result_agent_id TEXT,
    effective_cwd TEXT,
    error TEXT
);
CREATE INDEX IF NOT EXISTS idx_requests_status_created
    ON requests(status, created_at DESC);
CREATE INDEX IF NOT EXISTS idx_requests_source_created
    ON requests(source_box, created_at DESC);
"""

COLUMNS = (
    "id",
    "kind",
    "status",
    "host_label",
    "source_box",
    "target_box",
    "title",
    "summary",
    "cwd",
    "project",
    "prompt",
    "external_url",
    "created_at",
    "expires_at",
    "decided_at",
    "decision_note",
    "result_workspace_id",
    "result_agent_id",
    "effective_cwd",
    "error",
)


def _row_to_dict(row):
    data = {col: row[col] for col in COLUMNS}
    data["has_prompt"] = bool(data.get("prompt"))
    return data


class ApprovalStore:
    """SQLite-backed approval queue with atomic single-winner decision transitions."""

    def __init__(self, state_dir, *, uid=None, max_pending_per_box=DEFAULT_MAX_PENDING_PER_BOX):
        self.state_dir = Path(state_dir)
        self.uid = os.getuid() if uid is None else uid
        self.max_pending_per_box = max_pending_per_box
        ensure_private_dir(self.state_dir, self.uid)
        self.db_path = self.state_dir / "approvals.sqlite3"
        self.lock_path = self.state_dir / "approvals.lock"
        self._lock_fd = None
        self._conn = None

    def open(self):
        ensure_private_dir(self.state_dir, self.uid)
        fd = os.open(self.lock_path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            os.close(fd)
            raise ApprovalError(
                f"approval service already running for {self.state_dir}",
                code="already_running",
            ) from None
        os.fchmod(fd, 0o600)
        self._lock_fd = fd

        db_fd = os.open(self.db_path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
        try:
            os.fchmod(db_fd, 0o600)
        finally:
            os.close(db_fd)

        conn = sqlite3.connect(str(self.db_path), isolation_level=None, check_same_thread=False)
        conn.row_factory = sqlite3.Row
        conn.execute("PRAGMA journal_mode=WAL")
        conn.execute("PRAGMA synchronous=FULL")
        conn.executescript(SCHEMA)
        self._migrate_schema(conn)
        self._conn = conn
        self._recover_interrupted()

    def _migrate_schema(self, conn):
        existing = {
            row["name"] for row in conn.execute("PRAGMA table_info(requests)").fetchall()
        }
        if "project" not in existing:
            conn.execute("ALTER TABLE requests ADD COLUMN project TEXT")
        if "effective_cwd" not in existing:
            conn.execute("ALTER TABLE requests ADD COLUMN effective_cwd TEXT")

    def close(self):
        if self._conn is not None:
            self._conn.close()
            self._conn = None
        if self._lock_fd is not None:
            try:
                fcntl.flock(self._lock_fd, fcntl.LOCK_UN)
            finally:
                os.close(self._lock_fd)
                self._lock_fd = None

    def __enter__(self):
        self.open()
        return self

    def __exit__(self, exc_type, exc, tb):
        self.close()

    @contextmanager
    def _tx(self):
        if self._conn is None:
            raise ApprovalError("approval store is closed", code="store_closed")
        self._conn.execute("BEGIN IMMEDIATE")
        try:
            yield self._conn
        except BaseException:
            self._conn.execute("ROLLBACK")
            raise
        else:
            self._conn.execute("COMMIT")

    def _recover_interrupted(self):
        now = format_iso(utc_now())
        with self._tx() as conn:
            conn.execute(
                """
                UPDATE requests
                   SET status = 'uncertain',
                       decided_at = COALESCE(decided_at, ?),
                       error = 'approval service stopped while executing handoff; check target box Paseo before retrying'
                 WHERE status = 'executing'
                """,
                (now,),
            )

    def _expire_in_tx(self, conn, now_dt):
        rows = conn.execute(
            "SELECT id, expires_at FROM requests WHERE status = 'pending'"
        ).fetchall()
        expired_ids = [
            row["id"] for row in rows if parse_iso(row["expires_at"]) <= now_dt
        ]
        if expired_ids:
            now_iso = format_iso(now_dt)
            conn.executemany(
                "UPDATE requests SET status = 'expired', decided_at = ? WHERE id = ? AND status = 'pending'",
                [(now_iso, req_id) for req_id in expired_ids],
            )
        return expired_ids

    def expire_pending(self, now=None):
        now_dt = utc_now() if now is None else now
        with self._tx() as conn:
            expired_ids = self._expire_in_tx(conn, now_dt)
            if not expired_ids:
                return []
            placeholders = ",".join("?" for _ in expired_ids)
            rows = conn.execute(
                f"SELECT * FROM requests WHERE id IN ({placeholders})",
                expired_ids,
            ).fetchall()
            return [_row_to_dict(row) for row in rows]

    def create_handoff(
        self,
        *,
        host_label,
        source_box,
        target_box,
        title,
        summary,
        cwd,
        prompt,
        project=None,
        ttl_seconds=DEFAULT_TTL_SECONDS,
        now=None,
    ):
        now_dt = utc_now() if now is None else now
        created_at = format_iso(now_dt)
        expires_at = format_iso(now_dt + timedelta(seconds=ttl_seconds))
        req_id = f"apr_{secrets.token_hex(8)}"
        with self._tx() as conn:
            self._expire_in_tx(conn, now_dt)
            pending_count = conn.execute(
                "SELECT COUNT(*) FROM requests WHERE source_box = ? AND status = 'pending'",
                (source_box,),
            ).fetchone()[0]
            if pending_count >= self.max_pending_per_box:
                raise ApprovalError(
                    f"box {source_box!r} already has {pending_count} pending requests "
                    f"(limit {self.max_pending_per_box})",
                    code="too_many_pending",
                )
            conn.execute(
                """
                INSERT INTO requests (
                    id, kind, status, host_label, source_box, target_box,
                    title, summary, cwd, project, prompt, external_url,
                    created_at, expires_at
                ) VALUES (?, 'handoff', 'pending', ?, ?, ?, ?, ?, ?, ?, ?, NULL, ?, ?)
                """,
                (
                    req_id, host_label, source_box, target_box,
                    title, summary, cwd, project, prompt, created_at, expires_at,
                ),
            )
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (req_id,)).fetchone()
            return _row_to_dict(row)

    def create_external_link(
        self,
        *,
        host_label,
        source_box,
        title,
        summary,
        external_url,
        ttl_seconds=DEFAULT_TTL_SECONDS,
        now=None,
    ):
        """Record an external-signing item (e.g. future Arbiter sudo link) without in-Paseo approval."""
        now_dt = utc_now() if now is None else now
        created_at = format_iso(now_dt)
        expires_at = format_iso(now_dt + timedelta(seconds=ttl_seconds))
        req_id = f"apr_{secrets.token_hex(8)}"
        with self._tx() as conn:
            self._expire_in_tx(conn, now_dt)
            conn.execute(
                """
                INSERT INTO requests (
                    id, kind, status, host_label, source_box, target_box,
                    title, summary, cwd, project, prompt, external_url,
                    created_at, expires_at
                ) VALUES (?, 'external_link', 'pending', ?, ?, NULL, ?, ?, NULL, NULL, NULL, ?, ?, ?)
                """,
                (req_id, host_label, source_box, title, summary, external_url, created_at, expires_at),
            )
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (req_id,)).fetchone()
            return _row_to_dict(row)

    def get(self, request_id, *, source_box=None, now=None):
        if not isinstance(request_id, str) or not request_id:
            raise ApprovalError("request_id is required", code="invalid_request")
        now_dt = utc_now() if now is None else now
        with self._tx() as conn:
            self._expire_in_tx(conn, now_dt)
            if source_box is None:
                row = conn.execute(
                    "SELECT * FROM requests WHERE id = ?", (request_id,)
                ).fetchone()
            else:
                row = conn.execute(
                    "SELECT * FROM requests WHERE id = ? AND source_box = ?",
                    (request_id, source_box),
                ).fetchone()
            if row is None:
                raise ApprovalError(f"approval request not found: {request_id}", code="not_found")
            return _row_to_dict(row)

    def list_requests(self, *, source_box=None, status=None, limit=50, now=None):
        if status is not None and status != "all" and status not in ALL_STATUSES:
            raise ApprovalError(f"invalid status filter: {status!r}", code="invalid_request")
        if not isinstance(limit, int) or isinstance(limit, bool) or not (1 <= limit <= 200):
            raise ApprovalError("limit must be an integer between 1 and 200", code="invalid_request")
        now_dt = utc_now() if now is None else now
        clauses = []
        params = []
        if source_box is not None:
            clauses.append("source_box = ?")
            params.append(source_box)
        if status is not None and status != "all":
            clauses.append("status = ?")
            params.append(status)
        where = f"WHERE {' AND '.join(clauses)}" if clauses else ""
        with self._tx() as conn:
            self._expire_in_tx(conn, now_dt)
            rows = conn.execute(
                f"""
                SELECT * FROM requests
                {where}
                ORDER BY
                    CASE status WHEN 'pending' THEN 0 WHEN 'executing' THEN 1 ELSE 2 END,
                    created_at DESC
                LIMIT ?
                """,
                (*params, limit),
            ).fetchall()
            return [_row_to_dict(row) for row in rows]

    def begin_approve(self, request_id, *, note=None, now=None):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        expired = False
        with self._tx() as conn:
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            if row is None:
                raise ApprovalError(f"approval request not found: {request_id}", code="not_found")
            if row["kind"] != "handoff":
                raise ApprovalError(
                    "external approval items cannot be approved inside Paseo; open the external link",
                    code="external_approval_required",
                )
            if row["status"] != "pending":
                raise ApprovalError(
                    f"request {request_id} is already {row['status']}",
                    code="already_decided",
                )
            if parse_iso(row["expires_at"]) <= now_dt:
                conn.execute(
                    "UPDATE requests SET status = 'expired', decided_at = ? WHERE id = ?",
                    (now_iso, request_id),
                )
                expired = True
            else:
                conn.execute(
                    """
                    UPDATE requests
                       SET status = 'executing',
                           decided_at = ?,
                           decision_note = ?
                     WHERE id = ? AND status = 'pending'
                    """,
                    (now_iso, note, request_id),
                )
                updated = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
                return _row_to_dict(updated)
        if expired:
            raise ApprovalError(
                f"request {request_id} has expired",
                code="request_expired",
            )

    def finish_approve(self, request_id, *, workspace_id, agent_id, effective_cwd=None):
        with self._tx() as conn:
            conn.execute(
                """
                UPDATE requests
                   SET status = 'approved',
                       result_workspace_id = ?,
                       result_agent_id = ?,
                       effective_cwd = ?,
                       error = NULL
                 WHERE id = ? AND status = 'executing'
                """,
                (workspace_id, agent_id, effective_cwd, request_id),
            )
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            return _row_to_dict(row)

    def fail_approve(self, request_id, *, error, workspace_id=None, agent_id=None, uncertain=False):
        final_status = "uncertain" if uncertain else "failed"
        with self._tx() as conn:
            conn.execute(
                """
                UPDATE requests
                   SET status = ?,
                       result_workspace_id = COALESCE(?, result_workspace_id),
                       result_agent_id = COALESCE(?, result_agent_id),
                       error = ?
                 WHERE id = ? AND status = 'executing'
                """,
                (final_status, workspace_id, agent_id, str(error)[:1000], request_id),
            )
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            return _row_to_dict(row)

    def reject(self, request_id, *, note=None, now=None):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        expired = False
        with self._tx() as conn:
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            if row is None:
                raise ApprovalError(f"approval request not found: {request_id}", code="not_found")
            if row["status"] != "pending":
                raise ApprovalError(
                    f"request {request_id} is already {row['status']}",
                    code="already_decided",
                )
            if parse_iso(row["expires_at"]) <= now_dt:
                conn.execute(
                    "UPDATE requests SET status = 'expired', decided_at = ? WHERE id = ?",
                    (now_iso, request_id),
                )
                expired = True
            else:
                conn.execute(
                    """
                    UPDATE requests
                       SET status = 'rejected',
                           decided_at = ?,
                           decision_note = ?
                     WHERE id = ? AND status = 'pending'
                    """,
                    (now_iso, note, request_id),
                )
                updated = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
                return _row_to_dict(updated)
        if expired:
            raise ApprovalError(
                f"request {request_id} has expired",
                code="request_expired",
            )
