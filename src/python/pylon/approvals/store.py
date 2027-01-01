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
    LINK_FILTER_STATUSES,
    enrich_link,
    format_iso,
    is_privileged_return,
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
    source_agent_id TEXT,
    source_workspace_id TEXT,
    source_agent_title TEXT,
    link_id TEXT,
    lease_seconds INTEGER,
    error TEXT
);
CREATE INDEX IF NOT EXISTS idx_requests_status_created
    ON requests(status, created_at DESC);
CREATE INDEX IF NOT EXISTS idx_requests_source_created
    ON requests(source_box, created_at DESC);

CREATE TABLE IF NOT EXISTS links (
    id TEXT PRIMARY KEY,
    host_label TEXT NOT NULL,
    source_box TEXT NOT NULL,
    source_workspace_id TEXT,
    source_agent_id TEXT NOT NULL,
    source_agent_title TEXT,
    target_box TEXT NOT NULL,
    target_workspace_id TEXT NOT NULL,
    target_agent_id TEXT NOT NULL,
    title TEXT NOT NULL,
    status TEXT NOT NULL,
    created_at TEXT NOT NULL,
    lease_expires_at TEXT NOT NULL,
    closed_at TEXT,
    closed_by TEXT,
    last_message_at TEXT,
    message_count INTEGER NOT NULL DEFAULT 0
);
CREATE INDEX IF NOT EXISTS idx_links_status_created
    ON links(status, created_at DESC);
CREATE INDEX IF NOT EXISTS idx_links_source_created
    ON links(source_box, created_at DESC);
CREATE INDEX IF NOT EXISTS idx_links_target_created
    ON links(target_box, created_at DESC);

CREATE TABLE IF NOT EXISTS link_messages (
    id TEXT PRIMARY KEY,
    link_id TEXT NOT NULL,
    sender_box TEXT NOT NULL,
    recipient_box TEXT NOT NULL,
    status TEXT NOT NULL,
    via_request_id TEXT,
    text_bytes INTEGER NOT NULL,
    created_at TEXT NOT NULL,
    delivered_at TEXT,
    error TEXT
);
CREATE INDEX IF NOT EXISTS idx_link_messages_link_created
    ON link_messages(link_id, created_at DESC);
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
    "source_agent_id",
    "source_workspace_id",
    "source_agent_title",
    "link_id",
    "lease_seconds",
    "error",
)

LINK_COLUMNS = (
    "id",
    "host_label",
    "source_box",
    "source_workspace_id",
    "source_agent_id",
    "source_agent_title",
    "target_box",
    "target_workspace_id",
    "target_agent_id",
    "title",
    "status",
    "created_at",
    "lease_expires_at",
    "closed_at",
    "closed_by",
    "last_message_at",
    "message_count",
)

MESSAGE_COLUMNS = (
    "id",
    "link_id",
    "sender_box",
    "recipient_box",
    "status",
    "via_request_id",
    "text_bytes",
    "created_at",
    "delivered_at",
    "error",
)


def _row_to_dict(row):
    data = {col: row[col] for col in COLUMNS}
    data["has_prompt"] = bool(data.get("prompt"))
    return data


def _link_row_to_dict(row, *, now=None):
    return enrich_link({col: row[col] for col in LINK_COLUMNS}, now=now)


def _message_row_to_dict(row):
    return {col: row[col] for col in MESSAGE_COLUMNS}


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
        migrations = (
            ("project", "TEXT"),
            ("effective_cwd", "TEXT"),
            ("source_agent_id", "TEXT"),
            ("source_workspace_id", "TEXT"),
            ("source_agent_title", "TEXT"),
            ("link_id", "TEXT"),
            ("lease_seconds", "INTEGER"),
        )
        for col_name, col_type in migrations:
            if col_name not in existing:
                conn.execute(f"ALTER TABLE requests ADD COLUMN {col_name} {col_type}")
        conn.execute(
            "CREATE INDEX IF NOT EXISTS idx_requests_link_status ON requests(link_id, status)"
        )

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
            send_once_rows = conn.execute(
                """
                SELECT id, link_id FROM requests
                 WHERE status = 'executing' AND kind = 'link_renew' AND lease_seconds = 0
                """
            ).fetchall()
            for row in send_once_rows:
                link_id = row["link_id"]
                if not link_id:
                    continue
                conn.execute(
                    """
                    UPDATE links
                       SET status = 'closed',
                           closed_at = COALESCE(closed_at, ?),
                           closed_by = COALESCE(closed_by, 'send_once')
                     WHERE id = ? AND status = 'active'
                    """,
                    (now, link_id),
                )
                conn.execute(
                    """
                    UPDATE requests
                       SET status = 'rejected',
                           decided_at = ?,
                           decision_note = 'link closed after send-once'
                     WHERE kind = 'link_renew' AND link_id = ? AND status = 'pending' AND id != ?
                    """,
                    (now, link_id, row["id"]),
                )
            conn.execute(
                """
                UPDATE requests
                   SET status = 'uncertain',
                       decided_at = COALESCE(decided_at, ?),
                       error = 'approval service stopped while executing request; check target box Paseo before retrying'
                 WHERE status = 'executing'
                """,
                (now,),
            )
            conn.execute(
                """
                UPDATE link_messages
                   SET status = 'uncertain',
                       error = COALESCE(
                           error,
                           'approval service stopped while delivering message; check recipient box Paseo before retrying'
                       )
                 WHERE status = 'sending'
                """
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
        source_agent_id=None,
        source_workspace_id=None,
        source_agent_title=None,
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
                    created_at, expires_at,
                    source_agent_id, source_workspace_id, source_agent_title
                ) VALUES (?, 'handoff', 'pending', ?, ?, ?, ?, ?, ?, ?, ?, NULL, ?, ?, ?, ?, ?)
                """,
                (
                    req_id, host_label, source_box, target_box,
                    title, summary, cwd, project, prompt, created_at, expires_at,
                    source_agent_id, source_workspace_id, source_agent_title,
                ),
            )
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (req_id,)).fetchone()
            return _row_to_dict(row)

    def create_link_renew(
        self,
        *,
        host_label,
        link_id,
        sender_box,
        recipient_box,
        title,
        summary,
        prompt,
        sender_agent_id=None,
        sender_workspace_id=None,
        sender_agent_title=None,
        ttl_seconds=DEFAULT_TTL_SECONDS,
        now=None,
    ):
        now_dt = utc_now() if now is None else now
        created_at = format_iso(now_dt)
        expires_at = format_iso(now_dt + timedelta(seconds=ttl_seconds))
        req_id = f"apr_{secrets.token_hex(8)}"
        with self._tx() as conn:
            self._expire_in_tx(conn, now_dt)
            link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            if link_row is None:
                raise ApprovalError(f"cross-box link not found: {link_id}", code="not_found")
            if link_row["status"] != "active":
                raise ApprovalError(f"cross-box link {link_id} is closed", code="link_closed")
            existing = conn.execute(
                """
                SELECT id FROM requests
                 WHERE kind = 'link_renew' AND link_id = ? AND source_box = ? AND status = 'pending'
                """,
                (link_id, sender_box),
            ).fetchone()
            if existing is not None:
                raise ApprovalError(
                    f"a renewal request ({existing['id']}) is already pending for link {link_id}",
                    code="renewal_already_pending",
                )
            pending_count = conn.execute(
                "SELECT COUNT(*) FROM requests WHERE source_box = ? AND status = 'pending'",
                (sender_box,),
            ).fetchone()[0]
            if pending_count >= self.max_pending_per_box:
                raise ApprovalError(
                    f"box {sender_box!r} already has {pending_count} pending requests "
                    f"(limit {self.max_pending_per_box})",
                    code="too_many_pending",
                )
            conn.execute(
                """
                INSERT INTO requests (
                    id, kind, status, host_label, source_box, target_box,
                    title, summary, cwd, project, prompt, external_url,
                    created_at, expires_at,
                    source_agent_id, source_workspace_id, source_agent_title, link_id
                ) VALUES (?, 'link_renew', 'pending', ?, ?, ?, ?, ?, NULL, NULL, ?, NULL, ?, ?, ?, ?, ?, ?)
                """,
                (
                    req_id, host_label, sender_box, recipient_box,
                    title, summary, prompt, created_at, expires_at,
                    sender_agent_id, sender_workspace_id, sender_agent_title, link_id,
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

    def list_requests(
        self,
        *,
        source_box=None,
        status=None,
        limit=50,
        include_link_renew=True,
        now=None,
    ):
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
        if not include_link_renew:
            clauses.append("kind != 'link_renew'")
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

    def begin_approve(self, request_id, *, note=None, lease_seconds=None, now=None):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        expired = False
        link_closed = False
        with self._tx() as conn:
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            if row is None:
                raise ApprovalError(f"approval request not found: {request_id}", code="not_found")
            if row["kind"] not in ("handoff", "link_renew"):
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
            elif row["kind"] == "link_renew":
                link_row = conn.execute(
                    "SELECT status FROM links WHERE id = ?", (row["link_id"],)
                ).fetchone()
                if link_row is None or link_row["status"] != "active":
                    conn.execute(
                        """
                        UPDATE requests
                           SET status = 'rejected',
                               decided_at = ?,
                               decision_note = 'link closed'
                         WHERE id = ? AND status = 'pending'
                        """,
                        (now_iso, request_id),
                    )
                    link_closed = True
                else:
                    conn.execute(
                        """
                        UPDATE requests
                           SET status = 'executing',
                               decided_at = ?,
                               decision_note = ?,
                               lease_seconds = ?
                         WHERE id = ? AND status = 'pending'
                        """,
                        (now_iso, note, lease_seconds, request_id),
                    )
                    updated = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
                    return _row_to_dict(updated)
            else:
                conn.execute(
                    """
                    UPDATE requests
                       SET status = 'executing',
                           decided_at = ?,
                           decision_note = ?,
                           lease_seconds = ?
                     WHERE id = ? AND status = 'pending'
                    """,
                    (now_iso, note, lease_seconds, request_id),
                )
                updated = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
                return _row_to_dict(updated)
        if expired:
            raise ApprovalError(
                f"request {request_id} has expired",
                code="request_expired",
            )
        if link_closed:
            raise ApprovalError(
                f"cross-box link for request {request_id} is closed",
                code="link_closed",
            )

    def finish_approve(
        self,
        request_id,
        *,
        workspace_id,
        agent_id,
        effective_cwd=None,
        link_lease_expires_at=None,
        now=None,
    ):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        created_link = None
        with self._tx() as conn:
            row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            link_id = None
            if (
                row is not None
                and row["kind"] == "handoff"
                and row["source_agent_id"]
                and link_lease_expires_at is not None
            ):
                link_id = request_id
                conn.execute(
                    """
                    INSERT INTO links (
                        id, host_label, source_box, source_workspace_id,
                        source_agent_id, source_agent_title,
                        target_box, target_workspace_id, target_agent_id,
                        title, status, created_at, lease_expires_at,
                        closed_at, closed_by, last_message_at, message_count
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'active', ?, ?, NULL, NULL, NULL, 0)
                    """,
                    (
                        link_id,
                        row["host_label"],
                        row["source_box"],
                        row["source_workspace_id"],
                        row["source_agent_id"],
                        row["source_agent_title"],
                        row["target_box"],
                        workspace_id,
                        agent_id,
                        row["title"],
                        row["decided_at"] or now_iso,
                        link_lease_expires_at,
                    ),
                )
                link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
                created_link = _link_row_to_dict(link_row, now=now_dt)
            conn.execute(
                """
                UPDATE requests
                   SET status = 'approved',
                       result_workspace_id = ?,
                       result_agent_id = ?,
                       effective_cwd = ?,
                       link_id = COALESCE(?, link_id),
                       error = NULL
                 WHERE id = ? AND status = 'executing'
                """,
                (workspace_id, agent_id, effective_cwd, link_id, request_id),
            )
            updated = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            result = _row_to_dict(updated)
        if created_link is not None:
            result["link"] = created_link
        return result

    def finish_link_renew_approve(
        self,
        request_id,
        *,
        workspace_id,
        agent_id,
        message_id,
        sender_box,
        recipient_box,
        text_bytes,
        new_lease_expires_at=None,
        close_link=False,
        now=None,
    ):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        rejected_others = []
        with self._tx() as conn:
            req_row = conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            if req_row is None:
                raise ApprovalError(f"approval request not found: {request_id}", code="not_found")
            link_id = req_row["link_id"]
            updated_msg = conn.execute(
                """
                UPDATE link_messages
                   SET status = 'delivered',
                       delivered_at = ?,
                       error = NULL
                 WHERE id = ?
                """,
                (now_iso, message_id),
            )
            if updated_msg.rowcount == 0:
                conn.execute(
                    """
                    INSERT INTO link_messages (
                        id, link_id, sender_box, recipient_box, status,
                        via_request_id, text_bytes, created_at, delivered_at, error
                    ) VALUES (?, ?, ?, ?, 'delivered', ?, ?, ?, ?, NULL)
                    """,
                    (
                        message_id,
                        link_id,
                        sender_box,
                        recipient_box,
                        request_id,
                        text_bytes,
                        now_iso,
                        now_iso,
                    ),
                )
            link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            if link_row is not None:
                if close_link:
                    conn.execute(
                        """
                        UPDATE links
                           SET status = 'closed',
                               closed_at = COALESCE(closed_at, ?),
                               closed_by = COALESCE(closed_by, 'send_once'),
                               last_message_at = ?,
                               message_count = message_count + 1
                         WHERE id = ?
                        """,
                        (now_iso, now_iso, link_id),
                    )
                    other_rows = conn.execute(
                        """
                        SELECT id FROM requests
                         WHERE kind = 'link_renew' AND link_id = ? AND status = 'pending' AND id != ?
                        """,
                        (link_id, request_id),
                    ).fetchall()
                    if other_rows:
                        conn.executemany(
                            """
                            UPDATE requests
                               SET status = 'rejected',
                                   decided_at = ?,
                                   decision_note = 'link closed after send-once'
                             WHERE id = ? AND status = 'pending'
                            """,
                            [(now_iso, r["id"]) for r in other_rows],
                        )
                        placeholders = ",".join("?" for _ in other_rows)
                        updated_others = conn.execute(
                            f"SELECT * FROM requests WHERE id IN ({placeholders})",
                            [r["id"] for r in other_rows],
                        ).fetchall()
                        rejected_others = [_row_to_dict(r) for r in updated_others]
                else:
                    effective_expiry = new_lease_expires_at
                    if effective_expiry is not None:
                        existing_dt = parse_iso(link_row["lease_expires_at"])
                        new_dt = parse_iso(effective_expiry)
                        if existing_dt > new_dt:
                            effective_expiry = link_row["lease_expires_at"]
                    conn.execute(
                        """
                        UPDATE links
                           SET lease_expires_at = CASE
                                   WHEN status = 'active' THEN COALESCE(?, lease_expires_at)
                                   ELSE lease_expires_at
                               END,
                               last_message_at = ?,
                               message_count = message_count + 1
                         WHERE id = ?
                        """,
                        (effective_expiry, now_iso, link_id),
                    )
            conn.execute(
                """
                UPDATE requests
                   SET status = 'approved',
                       result_workspace_id = ?,
                       result_agent_id = ?,
                       error = NULL
                 WHERE id = ? AND status = 'executing'
                """,
                (workspace_id, agent_id, request_id),
            )
            updated_req = _row_to_dict(
                conn.execute("SELECT * FROM requests WHERE id = ?", (request_id,)).fetchone()
            )
            updated_link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            updated_link = (
                _link_row_to_dict(updated_link_row, now=now_dt)
                if updated_link_row is not None else None
            )
        if updated_link is not None:
            updated_req["link"] = updated_link
        return updated_req, updated_link, rejected_others

    def begin_link_message(
        self,
        *,
        message_id,
        link_id,
        sender_box,
        recipient_box,
        text_bytes,
        via_request_id=None,
        require_active_lease=False,
        allow_privileged_return=False,
        now=None,
    ):
        """Atomically re-verify link state and persist a 'sending' audit row before delivery."""
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        with self._tx() as conn:
            link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            if link_row is None:
                raise ApprovalError(f"cross-box link not found: {link_id}", code="not_found")
            if link_row["status"] != "active":
                raise ApprovalError(f"cross-box link {link_id} is closed", code="link_closed")
            link_dict = _link_row_to_dict(link_row, now=now_dt)
            if require_active_lease:
                allowed = link_dict["lease_active"] or (
                    allow_privileged_return and is_privileged_return(link_dict, sender_box)
                )
                if not allowed:
                    return None
            conn.execute(
                """
                INSERT INTO link_messages (
                    id, link_id, sender_box, recipient_box, status,
                    via_request_id, text_bytes, created_at, delivered_at, error
                ) VALUES (?, ?, ?, ?, 'sending', ?, ?, ?, NULL, NULL)
                """,
                (
                    message_id,
                    link_id,
                    sender_box,
                    recipient_box,
                    via_request_id,
                    text_bytes,
                    now_iso,
                ),
            )
            return link_dict

    def finish_link_message(
        self,
        *,
        message_id,
        link_id,
        status,
        error=None,
        now=None,
    ):
        """Transition a persisted 'sending' audit row to delivered/failed/uncertain."""
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        delivered_at = now_iso if status == "delivered" else None
        with self._tx() as conn:
            conn.execute(
                """
                UPDATE link_messages
                   SET status = ?,
                       delivered_at = ?,
                       error = ?
                 WHERE id = ?
                """,
                (
                    status,
                    delivered_at,
                    str(error)[:1000] if error else None,
                    message_id,
                ),
            )
            if status == "delivered":
                conn.execute(
                    """
                    UPDATE links
                       SET last_message_at = ?,
                           message_count = message_count + 1
                     WHERE id = ?
                    """,
                    (now_iso, link_id),
                )
            link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            return _link_row_to_dict(link_row, now=now_dt) if link_row is not None else None

    def record_link_message(
        self,
        *,
        message_id,
        link_id,
        sender_box,
        recipient_box,
        status,
        text_bytes,
        via_request_id=None,
        error=None,
        now=None,
    ):
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        delivered_at = now_iso if status == "delivered" else None
        with self._tx() as conn:
            conn.execute(
                """
                INSERT INTO link_messages (
                    id, link_id, sender_box, recipient_box, status,
                    via_request_id, text_bytes, created_at, delivered_at, error
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    message_id,
                    link_id,
                    sender_box,
                    recipient_box,
                    status,
                    via_request_id,
                    text_bytes,
                    now_iso,
                    delivered_at,
                    str(error)[:1000] if error else None,
                ),
            )
            if status == "delivered":
                conn.execute(
                    """
                    UPDATE links
                       SET last_message_at = ?,
                           message_count = message_count + 1
                     WHERE id = ?
                    """,
                    (now_iso, link_id),
                )
            link_row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            return _link_row_to_dict(link_row, now=now_dt) if link_row is not None else None

    def get_link(self, link_id, *, box=None, include_messages=False, now=None):
        if not isinstance(link_id, str) or not link_id:
            raise ApprovalError("link_id is required", code="invalid_request")
        now_dt = utc_now() if now is None else now
        with self._tx() as conn:
            if box is None:
                row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            else:
                row = conn.execute(
                    "SELECT * FROM links WHERE id = ? AND (source_box = ? OR target_box = ?)",
                    (link_id, box, box),
                ).fetchone()
            if row is None:
                raise ApprovalError(f"cross-box link not found: {link_id}", code="not_found")
            result = _link_row_to_dict(row, now=now_dt)
            if include_messages:
                msg_rows = conn.execute(
                    """
                    SELECT * FROM link_messages
                     WHERE link_id = ?
                     ORDER BY created_at DESC
                     LIMIT 20
                    """,
                    (link_id,),
                ).fetchall()
                result["recent_messages"] = [_message_row_to_dict(r) for r in msg_rows]
            return result

    def list_links(self, *, box=None, status=None, limit=50, now=None):
        if status is not None and status not in LINK_FILTER_STATUSES:
            raise ApprovalError(f"invalid link status filter: {status!r}", code="invalid_request")
        if not isinstance(limit, int) or isinstance(limit, bool) or not (1 <= limit <= 200):
            raise ApprovalError("limit must be an integer between 1 and 200", code="invalid_request")
        now_dt = utc_now() if now is None else now
        with self._tx() as conn:
            if box is None:
                rows = conn.execute(
                    "SELECT * FROM links ORDER BY created_at DESC"
                ).fetchall()
            else:
                rows = conn.execute(
                    """
                    SELECT * FROM links
                     WHERE source_box = ? OR target_box = ?
                     ORDER BY created_at DESC
                    """,
                    (box, box),
                ).fetchall()
        enriched = [_link_row_to_dict(row, now=now_dt) for row in rows]
        if status is not None and status != "all":
            enriched = [item for item in enriched if item["effective_status"] == status]
        order = {"active": 0, "expired": 1, "closed": 2}
        enriched.sort(key=lambda item: order.get(item["effective_status"], 3))
        return enriched[:limit]

    def renew_link(self, link_id, *, lease_seconds, now=None):
        if not isinstance(link_id, str) or not link_id:
            raise ApprovalError("link_id is required", code="invalid_request")
        now_dt = utc_now() if now is None else now
        new_dt = now_dt + timedelta(seconds=lease_seconds)
        with self._tx() as conn:
            row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            if row is None:
                raise ApprovalError(f"cross-box link not found: {link_id}", code="not_found")
            if row["status"] != "active":
                raise ApprovalError(f"cross-box link {link_id} is closed", code="link_closed")
            existing_dt = parse_iso(row["lease_expires_at"])
            target_dt = existing_dt if existing_dt > new_dt else new_dt
            conn.execute(
                "UPDATE links SET lease_expires_at = ? WHERE id = ?",
                (format_iso(target_dt), link_id),
            )
            updated = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            return _link_row_to_dict(updated, now=now_dt)

    def close_link(self, link_id, *, closed_by, box=None, now=None):
        if not isinstance(link_id, str) or not link_id:
            raise ApprovalError("link_id is required", code="invalid_request")
        now_dt = utc_now() if now is None else now
        now_iso = format_iso(now_dt)
        rejected_pending = []
        with self._tx() as conn:
            if box is None:
                row = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            else:
                row = conn.execute(
                    "SELECT * FROM links WHERE id = ? AND (source_box = ? OR target_box = ?)",
                    (link_id, box, box),
                ).fetchone()
            if row is None:
                raise ApprovalError(f"cross-box link not found: {link_id}", code="not_found")
            if row["status"] == "active":
                conn.execute(
                    """
                    UPDATE links
                       SET status = 'closed',
                           closed_at = ?,
                           closed_by = ?
                     WHERE id = ? AND status = 'active'
                    """,
                    (now_iso, closed_by, link_id),
                )
            pending_rows = conn.execute(
                """
                SELECT id FROM requests
                 WHERE kind = 'link_renew' AND link_id = ? AND status = 'pending'
                """,
                (link_id,),
            ).fetchall()
            if pending_rows:
                conn.executemany(
                    """
                    UPDATE requests
                       SET status = 'rejected',
                           decided_at = ?,
                           decision_note = ?
                     WHERE id = ? AND status = 'pending'
                    """,
                    [(now_iso, f"link closed by {closed_by}", r["id"]) for r in pending_rows],
                )
                placeholders = ",".join("?" for _ in pending_rows)
                updated_reqs = conn.execute(
                    f"SELECT * FROM requests WHERE id IN ({placeholders})",
                    [r["id"] for r in pending_rows],
                ).fetchall()
                rejected_pending = [_row_to_dict(r) for r in updated_reqs]
            updated = conn.execute("SELECT * FROM links WHERE id = ?", (link_id,)).fetchone()
            return _link_row_to_dict(updated, now=now_dt), rejected_pending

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
