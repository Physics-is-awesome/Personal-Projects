"""SQLite persistence layer (standard-library ``sqlite3``).

The connection runs in autocommit mode (``isolation_level=None``): each single
statement is atomic, and multi-statement changes use :meth:`Database.transaction`.
WAL journaling keeps readers (e.g. the ``status`` command) from blocking the
service while it is running.
"""

from __future__ import annotations

import sqlite3
from collections.abc import Iterator, Sequence
from contextlib import contextmanager
from datetime import datetime
from pathlib import Path
from typing import Any

from .models import VideoRecord, VideoStatus
from .timeutil import EPOCH, from_iso, to_iso

SCHEMA_PATH = Path(__file__).with_name("schema.sql")
SCHEMA_VERSION = 1

# Statuses that mean "this content is already spoken for".
_ACTIVE_STATUSES: tuple[VideoStatus, ...] = (
    VideoStatus.QUEUED,
    VideoStatus.PROCESSING,
    VideoStatus.PUBLISHED,
)


def _opt_dt(value: str | None) -> datetime | None:
    return from_iso(value) if value else None


def _row_to_video(row: sqlite3.Row) -> VideoRecord:
    return VideoRecord(
        id=row["id"],
        drive_file_id=row["drive_file_id"],
        filename=row["filename"],
        md5=row["md5"],
        size_bytes=row["size_bytes"],
        caption=row["caption"],
        status=VideoStatus(row["status"]),
        scheduled_for=_opt_dt(row["scheduled_for"]),
        attempts=row["attempts"],
        next_attempt_at=_opt_dt(row["next_attempt_at"]),
        container_id=row["container_id"],
        instagram_media_id=row["instagram_media_id"],
        uploaded_at=_opt_dt(row["uploaded_at"]),
        drive_moved=bool(row["drive_moved"]),
        last_error=row["last_error"],
        created_at=from_iso(row["created_at"]),
        updated_at=from_iso(row["updated_at"]),
    )


class Database:
    """Thin, explicit data-access layer. One instance per process (single-threaded use)."""

    def __init__(self, path: Path | str) -> None:
        self.path = str(path)
        if self.path != ":memory:":
            Path(self.path).parent.mkdir(parents=True, exist_ok=True)
        self._conn = sqlite3.connect(self.path, isolation_level=None, timeout=30.0)
        self._conn.row_factory = sqlite3.Row
        self._conn.execute("PRAGMA journal_mode=WAL")
        self._conn.execute("PRAGMA foreign_keys=ON")
        self._conn.execute("PRAGMA busy_timeout=30000")
        self._init_schema()

    # ------------------------------------------------------------------ plumbing
    def _init_schema(self) -> None:
        self._conn.executescript(SCHEMA_PATH.read_text(encoding="utf-8"))
        row = self._conn.execute("SELECT MAX(version) FROM schema_version").fetchone()
        current = row[0]
        if current is None:
            self._conn.execute("INSERT INTO schema_version (version) VALUES (?)", (SCHEMA_VERSION,))
        elif current > SCHEMA_VERSION:
            raise RuntimeError(f"database schema v{current} is newer than this application (v{SCHEMA_VERSION})")
        # Future migrations: `if current < 2: ...` blocks go here.

    @contextmanager
    def transaction(self) -> Iterator[sqlite3.Connection]:
        """``BEGIN IMMEDIATE`` ... ``COMMIT`` (``ROLLBACK`` on error)."""
        self._conn.execute("BEGIN IMMEDIATE")
        try:
            yield self._conn
        except BaseException:
            self._conn.execute("ROLLBACK")
            raise
        else:
            self._conn.execute("COMMIT")

    def close(self) -> None:
        self._conn.close()

    # -------------------------------------------------------------------- reads
    def get(self, video_id: int) -> VideoRecord | None:
        row = self._conn.execute("SELECT * FROM videos WHERE id = ?", (video_id,)).fetchone()
        return _row_to_video(row) if row else None

    def get_by_drive_id(self, drive_file_id: str) -> VideoRecord | None:
        row = self._conn.execute("SELECT * FROM videos WHERE drive_file_id = ?", (drive_file_id,)).fetchone()
        return _row_to_video(row) if row else None

    def find_duplicate(
        self,
        md5: str | None,
        *,
        exclude_id: int | None = None,
        statuses: Sequence[VideoStatus] = _ACTIVE_STATUSES,
    ) -> VideoRecord | None:
        """Another video with identical content that is queued, in flight, or published."""
        if not md5:
            return None
        marks = ",".join("?" for _ in statuses)
        row = self._conn.execute(
            f"SELECT * FROM videos WHERE md5 = ? AND id != ? AND status IN ({marks}) ORDER BY id LIMIT 1",
            (md5, exclude_id if exclude_id is not None else -1, *[str(s) for s in statuses]),
        ).fetchone()
        return _row_to_video(row) if row else None

    def due_videos(self, now: datetime, *, respect_schedule: bool, limit: int) -> list[VideoRecord]:
        """Queued videos that may be attempted right now, oldest first."""
        rows = self._conn.execute(
            """
            SELECT * FROM videos
             WHERE status = 'queued'
               AND (next_attempt_at IS NULL OR next_attempt_at <= :now)
               AND (:respect = 0 OR scheduled_for IS NULL OR scheduled_for <= :now)
             ORDER BY COALESCE(scheduled_for, created_at), id
             LIMIT :limit
            """,
            {"now": to_iso(now), "respect": 1 if respect_schedule else 0, "limit": limit},
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    def next_due_at(self, *, respect_schedule: bool) -> datetime | None:
        """Earliest time any queued video becomes eligible (EPOCH if already eligible)."""
        if respect_schedule:
            sql = (
                "SELECT MIN(MAX(COALESCE(next_attempt_at, ''), COALESCE(scheduled_for, ''))) "
                "FROM videos WHERE status = 'queued'"
            )
        else:
            sql = "SELECT MIN(COALESCE(next_attempt_at, '')) FROM videos WHERE status = 'queued'"
        value = self._conn.execute(sql).fetchone()[0]
        if value is None:
            return None
        return from_iso(value) if value else EPOCH

    def interrupted(self) -> list[VideoRecord]:
        """Rows left in ``processing`` by a crash / hard stop."""
        rows = self._conn.execute("SELECT * FROM videos WHERE status = 'processing' ORDER BY id").fetchall()
        return [_row_to_video(r) for r in rows]

    def published_unmoved(self) -> list[VideoRecord]:
        """Published videos whose Drive move still has to happen (or be retried)."""
        rows = self._conn.execute(
            "SELECT * FROM videos WHERE status = 'published' AND drive_moved = 0 ORDER BY id"
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    def queued_in_order(self) -> list[VideoRecord]:
        rows = self._conn.execute(
            "SELECT * FROM videos WHERE status = 'queued' ORDER BY COALESCE(scheduled_for, created_at), id"
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    def unscheduled_queued(self) -> list[VideoRecord]:
        rows = self._conn.execute(
            "SELECT * FROM videos WHERE status = 'queued' AND scheduled_for IS NULL ORDER BY created_at, id"
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    def overdue_scheduled(self, now: datetime) -> list[VideoRecord]:
        rows = self._conn.execute(
            "SELECT * FROM videos WHERE status = 'queued' AND scheduled_for IS NOT NULL AND scheduled_for <= ? "
            "ORDER BY scheduled_for, id",
            (to_iso(now),),
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    def latest_scheduled_for(self) -> datetime | None:
        value = self._conn.execute(
            "SELECT MAX(scheduled_for) FROM videos WHERE status IN ('queued', 'processing')"
        ).fetchone()[0]
        return from_iso(value) if value else None

    def stats(self) -> dict[str, int]:
        rows = self._conn.execute("SELECT status, COUNT(*) AS n FROM videos GROUP BY status").fetchall()
        return {r["status"]: r["n"] for r in rows}

    def recent_failures(self, limit: int = 10) -> list[dict[str, Any]]:
        rows = self._conn.execute(
            """
            SELECT f.occurred_at, f.stage, f.error_type, f.message, f.retryable, v.filename
              FROM failures f JOIN videos v ON v.id = f.video_id
             ORDER BY f.id DESC LIMIT ?
            """,
            (limit,),
        ).fetchall()
        return [dict(r) for r in rows]

    def recent_published(self, limit: int = 5) -> list[VideoRecord]:
        rows = self._conn.execute(
            "SELECT * FROM videos WHERE status = 'published' ORDER BY uploaded_at DESC, id DESC LIMIT ?", (limit,)
        ).fetchall()
        return [_row_to_video(r) for r in rows]

    # ------------------------------------------------------------------- writes
    def insert_video(
        self,
        *,
        drive_file_id: str,
        filename: str,
        md5: str | None,
        size_bytes: int | None,
        caption: str,
        status: VideoStatus,
        now: datetime,
        scheduled_for: datetime | None = None,
        last_error: str | None = None,
        instagram_media_id: str | None = None,
        uploaded_at: datetime | None = None,
        drive_moved: bool = False,
    ) -> int | None:
        """Insert a new video. Returns its id, or ``None`` if this Drive file is already known.

        The last three arguments exist for re-importing a file that Drive says was already
        published (see ``ReelsService._import_stamped``).
        """
        cursor = self._conn.execute(
            """
            INSERT INTO videos (drive_file_id, filename, md5, size_bytes, caption, status,
                                scheduled_for, last_error, instagram_media_id, uploaded_at,
                                drive_moved, created_at, updated_at)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            ON CONFLICT (drive_file_id) DO NOTHING
            """,
            (
                drive_file_id,
                filename,
                md5,
                size_bytes,
                caption,
                str(status),
                to_iso(scheduled_for) if scheduled_for else None,
                last_error,
                instagram_media_id,
                to_iso(uploaded_at) if uploaded_at else None,
                1 if drive_moved else 0,
                to_iso(now),
                to_iso(now),
            ),
        )
        return cursor.lastrowid if cursor.rowcount else None

    def _update(self, video_id: int, now: datetime, **columns: Any) -> None:
        assignments = ", ".join(f"{name} = ?" for name in columns) + ", updated_at = ?"
        values = [str(v) if isinstance(v, VideoStatus) else v for v in columns.values()]
        self._conn.execute(f"UPDATE videos SET {assignments} WHERE id = ?", (*values, to_iso(now), video_id))

    def mark_processing(self, video_id: int, now: datetime) -> None:
        self._update(video_id, now, status=VideoStatus.PROCESSING)

    def release(self, video_id: int, now: datetime) -> None:
        """Put an in-flight video back in the queue without counting an attempt."""
        self._update(video_id, now, status=VideoStatus.QUEUED)

    def set_container(self, video_id: int, container_id: str | None, now: datetime) -> None:
        self._update(video_id, now, container_id=container_id)

    def set_caption(self, video_id: int, caption: str, now: datetime) -> None:
        self._update(video_id, now, caption=caption)

    def reschedule(self, video_id: int, when: datetime, now: datetime) -> None:
        self._update(video_id, now, scheduled_for=to_iso(when))

    def mark_published(self, video_id: int, media_id: str | None, when: datetime, *, note: str | None = None) -> None:
        self._update(
            video_id,
            when,
            status=VideoStatus.PUBLISHED,
            instagram_media_id=media_id,
            uploaded_at=to_iso(when),
            next_attempt_at=None,
            last_error=note,
        )

    def mark_moved(self, video_id: int, now: datetime) -> None:
        self._update(video_id, now, drive_moved=1)

    def schedule_retry(self, video_id: int, *, attempts: int, next_attempt_at: datetime, error: str, now: datetime) -> None:
        self._update(
            video_id,
            now,
            status=VideoStatus.QUEUED,
            attempts=attempts,
            next_attempt_at=to_iso(next_attempt_at),
            last_error=error[:2000],
        )

    def set_terminal(self, video_id: int, status: VideoStatus, error: str, now: datetime, *, attempts: int | None = None) -> None:
        """Move a video to ``failed`` / ``invalid`` / ``duplicate``."""
        columns: dict[str, Any] = {"status": status, "last_error": error[:2000], "next_attempt_at": None}
        if attempts is not None:
            columns["attempts"] = attempts
        self._update(video_id, now, **columns)

    def record_failure(
        self,
        video_id: int,
        *,
        stage: str,
        error_type: str,
        message: str,
        retryable: bool,
        now: datetime,
    ) -> None:
        self._conn.execute(
            "INSERT INTO failures (video_id, occurred_at, stage, error_type, message, retryable) VALUES (?,?,?,?,?,?)",
            (video_id, to_iso(now), stage, error_type, message[:2000], 1 if retryable else 0),
        )

    def requeue_failed(self, now: datetime, *, include_invalid: bool = False) -> int:
        """Reset ``failed`` (and optionally ``invalid``) videos so they are retried. Returns the count."""
        statuses = ["failed"] + (["invalid"] if include_invalid else [])
        marks = ",".join("?" for _ in statuses)
        cursor = self._conn.execute(
            f"""
            UPDATE videos
               SET status = 'queued', attempts = 0, next_attempt_at = NULL, container_id = NULL,
                   last_error = NULL, updated_at = ?
             WHERE status IN ({marks})
            """,
            (to_iso(now), *statuses),
        )
        return cursor.rowcount

    # ---------------------------------------------------------------- key/value
    def get_state(self, key: str) -> str | None:
        row = self._conn.execute("SELECT value FROM state WHERE key = ?", (key,)).fetchone()
        return row["value"] if row else None

    def set_state(self, key: str, value: str, now: datetime) -> None:
        self._conn.execute(
            """
            INSERT INTO state (key, value, updated_at) VALUES (?, ?, ?)
            ON CONFLICT (key) DO UPDATE SET value = excluded.value, updated_at = excluded.updated_at
            """,
            (key, value, to_iso(now)),
        )

    def delete_state(self, key: str) -> None:
        self._conn.execute("DELETE FROM state WHERE key = ?", (key,))
