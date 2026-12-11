from __future__ import annotations

from datetime import UTC, datetime, timedelta
from pathlib import Path

import pytest

from reels_bot.db import Database
from reels_bot.models import VideoStatus

NOW = datetime(2026, 11, 16, 12, 0, 0, tzinfo=UTC)


def add(db: Database, file_id: str, *, md5: str | None = "m", status: VideoStatus = VideoStatus.QUEUED, **kw) -> int:  # type: ignore[no-untyped-def]
    video_id = db.insert_video(
        drive_file_id=file_id, filename=f"{file_id}.mp4", md5=md5, size_bytes=10, caption="c", status=status, now=NOW, **kw
    )
    assert video_id is not None
    return video_id


def test_insert_is_idempotent_per_drive_file(db: Database) -> None:
    first = add(db, "a")
    again = db.insert_video(drive_file_id="a", filename="a.mp4", md5="m", size_bytes=1, caption="", status=VideoStatus.QUEUED, now=NOW)
    assert first and again is None


def test_schema_has_required_tables(db: Database) -> None:
    tables = {r["name"] for r in db._conn.execute("SELECT name FROM sqlite_master WHERE type='table'")}  # noqa: SLF001
    assert {"videos", "failures", "state", "schema_version"} <= tables


def test_schema_init_is_idempotent(tmp_path: Path) -> None:
    path = tmp_path / "x.db"
    Database(path).close()
    Database(path).close()  # re-applying the schema must not fail


def test_published_md5_unique_index_blocks_double_publish(db: Database) -> None:
    first = add(db, "a", md5="same")
    second = add(db, "b", md5="same")
    db.mark_published(first, "m1", NOW)
    with pytest.raises(Exception, match="UNIQUE"):
        db.mark_published(second, "m2", NOW)


def test_find_duplicate_ignores_failed_and_invalid(db: Database) -> None:
    add(db, "a", md5="x", status=VideoStatus.FAILED)
    add(db, "b", md5="y", status=VideoStatus.INVALID)
    assert db.find_duplicate("x") is None and db.find_duplicate("y") is None
    queued = add(db, "c", md5="x")
    dup = db.find_duplicate("x")
    assert dup is not None and dup.id == queued
    assert db.find_duplicate("x", exclude_id=queued) is None
    assert db.find_duplicate(None) is None


def test_due_videos_respects_backoff_and_schedule(db: Database) -> None:
    now_v = add(db, "now")
    later = add(db, "later", scheduled_for=NOW + timedelta(hours=1))
    past = add(db, "past", scheduled_for=NOW - timedelta(hours=1))
    backoff = add(db, "backoff")
    db.schedule_retry(backoff, attempts=1, next_attempt_at=NOW + timedelta(minutes=5), error="e", now=NOW)

    immediate = {v.id for v in db.due_videos(NOW, respect_schedule=False, limit=10)}
    assert immediate == {now_v, later, past}  # backoff still honoured, schedule ignored

    scheduled = [v.id for v in db.due_videos(NOW, respect_schedule=True, limit=10)]
    assert set(scheduled) == {now_v, past} and later not in scheduled


def test_due_videos_orders_by_schedule_then_creation(db: Database) -> None:
    a = add(db, "a", scheduled_for=NOW - timedelta(hours=1))
    b = add(db, "b", scheduled_for=NOW - timedelta(hours=3))
    assert [v.id for v in db.due_videos(NOW, respect_schedule=True, limit=10)] == [b, a]


def test_next_due_at(db: Database) -> None:
    assert db.next_due_at(respect_schedule=True) is None
    vid = add(db, "a", scheduled_for=NOW + timedelta(hours=2))
    assert db.next_due_at(respect_schedule=True) == NOW + timedelta(hours=2)
    db.schedule_retry(vid, attempts=1, next_attempt_at=NOW + timedelta(hours=5), error="e", now=NOW)
    assert db.next_due_at(respect_schedule=True) == NOW + timedelta(hours=5)


def test_requeue_failed(db: Database) -> None:
    failed = add(db, "a")
    invalid = add(db, "b")
    db.set_terminal(failed, VideoStatus.FAILED, "x", NOW, attempts=5)
    db.set_terminal(invalid, VideoStatus.INVALID, "y", NOW)
    assert db.requeue_failed(NOW) == 1
    assert db.get(failed).status is VideoStatus.QUEUED and db.get(failed).attempts == 0  # type: ignore[union-attr]
    assert db.get(invalid).status is VideoStatus.INVALID  # type: ignore[union-attr]
    assert db.requeue_failed(NOW, include_invalid=True) == 1


def test_failures_are_recorded_and_listed(db: Database) -> None:
    vid = add(db, "a")
    db.record_failure(vid, stage="publish", error_type="TransientError", message="boom", retryable=True, now=NOW)
    rows = db.recent_failures()
    assert rows[0]["message"] == "boom" and rows[0]["filename"] == "a.mp4" and rows[0]["retryable"] == 1


def test_state_roundtrip(db: Database) -> None:
    assert db.get_state("k") is None
    db.set_state("k", "v1", NOW)
    db.set_state("k", "v2", NOW)
    assert db.get_state("k") == "v2"
    db.delete_state("k")
    assert db.get_state("k") is None


def test_data_survives_reopen(tmp_path: Path) -> None:
    path = tmp_path / "persist.db"
    first = Database(path)
    vid = add(first, "a", scheduled_for=NOW + timedelta(hours=1))
    first.close()
    second = Database(path)
    video = second.get(vid)
    assert video is not None and video.scheduled_for == NOW + timedelta(hours=1)
    second.close()
