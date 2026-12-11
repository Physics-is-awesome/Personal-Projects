"""End-to-end tests of the orchestration loop using in-memory Drive/Instagram fakes."""

from __future__ import annotations

import dataclasses
from collections.abc import Callable
from datetime import UTC, datetime, time, timedelta

from reels_bot.db import Database
from reels_bot.errors import (
    AuthError,
    ContainerExpiredError,
    InvalidVideoError,
    NotFoundError,
    PermanentError,
    RateLimitError,
    TransientError,
)
from reels_bot.models import STAMP_MEDIA_ID_KEY, STAMP_POSTED_AT_KEY, ContainerStatus, Quota, VideoStatus
from reels_bot.service import PAUSE_KEY
from tests.conftest import Harness


Factory = Callable[..., Harness]


def only_video(h: Harness, filename: str):  # type: ignore[no-untyped-def]
    video = next(v for v in _all(h.db) if v.filename == filename)
    return video


def _all(db: Database):  # type: ignore[no-untyped-def]
    rows = db._conn.execute("SELECT id FROM videos ORDER BY id").fetchall()  # noqa: SLF001
    return [db.get(r["id"]) for r in rows]


# ------------------------------------------------------------------ happy path
def test_new_video_is_uploaded_with_csv_caption_then_moved_and_recorded(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "Hello world", "#one two"))

    report = h.service.run_once()

    assert (report.discovered, report.published) == (1, 1)
    assert h.ig.created == ["Hello world\n\n#one #two"]  # caption + hashtags from the CSV
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.PUBLISHED
    assert video.instagram_media_id == "media-c1"  # media id recorded
    assert video.uploaded_at == h.clock.now  # upload timestamp recorded
    assert video.drive_moved and h.drive.moves == [video.drive_file_id]  # moved pending -> uploaded
    assert video.attempts == 0


def test_already_uploaded_videos_are_not_processed_again(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.service.run_once()
    # Simulate the Drive move not having stuck: the file is still listed in pending/.
    h.drive.pending["again"] = h.drive.uploaded[next(iter(h.drive.uploaded))]
    h.service.run_once()
    h.service.run_once()
    assert len(h.ig.created) == 1


def test_non_mp4_files_are_ignored(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("notes.txt", mime="text/plain")
    h.drive.add_video("clip.mov", mime="video/quicktime")
    h.service.run_once()
    assert _all(h.db) == [] and h.ig.created == []


def test_caption_lookup_is_case_insensitive_and_extension_optional(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("Clip.MP4")
    h.set_captions(("clip", "found it", ""))
    h.service.run_once()
    assert h.ig.created == ["found it"]


# ------------------------------------------------------------------- captions
def test_video_without_caption_row_waits_until_row_is_added(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.service.run_once()
    assert _all(h.db) == [] and h.ig.created == []  # not stored, not posted

    h.set_captions(("a.mp4", "now with caption", ""))
    h.service.run_once()
    assert h.ig.created == ["now with caption"]


def test_require_caption_false_posts_with_empty_caption(harness: Factory) -> None:
    h = harness(require_caption=False)
    h.drive.add_video("a.mp4")
    h.service.run_once()
    assert h.ig.created == [""]


def test_caption_edited_after_queueing_uses_latest_csv(harness: Factory) -> None:
    h = harness(posts_per_day=1, posting_window_start=time(9, 0), posting_window_end=time(21, 0))
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "old", ""))
    h.service.run_once()  # queued for a future slot
    assert h.ig.created == []
    h.set_captions(("a.mp4", "fixed typo", ""))
    h.clock.advance(days=1)
    h.service.run_once()
    assert h.ig.created == ["fixed typo"]


# --------------------------------------------------------- invalid / duplicate
def test_empty_file_is_marked_invalid_and_never_retried(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("empty.mp4", data=b"")
    h.set_captions(("empty.mp4", "x", ""))
    h.service.run_once()
    h.service.run_once()
    assert only_video(h, "empty.mp4").status is VideoStatus.INVALID
    assert h.ig.created == []


def test_file_that_is_not_really_an_mp4_is_marked_invalid(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("fake.mp4", data=b"this is definitely not a video file at all")
    h.set_captions(("fake.mp4", "x", ""))
    h.service.run_once()
    video = only_video(h, "fake.mp4")
    assert video.status is VideoStatus.INVALID and "ftyp" in (video.last_error or "")
    assert h.ig.created == []


def test_instagram_rejecting_the_video_marks_it_invalid(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.ready_error = InvalidVideoError("Instagram rejected the video: bad codec")
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.INVALID and video.attempts == 0
    assert h.db.recent_failures()[0]["retryable"] == 0


def test_same_content_under_two_filenames_is_uploaded_once(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4", md5="SAME")
    h.drive.add_video("a_copy.mp4", md5="SAME")
    h.set_captions(("a.mp4", "x", ""), ("a_copy.mp4", "x", ""))
    h.service.run_once()
    assert len(h.ig.created) == 1
    assert only_video(h, "a_copy.mp4").status is VideoStatus.DUPLICATE


def test_reuploading_published_content_is_blocked(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4", md5="SAME")
    h.set_captions(("a.mp4", "x", ""), ("renamed.mp4", "x", ""))
    h.service.run_once()
    h.drive.add_video("renamed.mp4", md5="SAME")  # same bytes dropped in again later
    h.service.run_once()
    assert len(h.ig.created) == 1
    assert only_video(h, "renamed.mp4").status is VideoStatus.DUPLICATE


# --------------------------------------------------------- transient failures
def test_transient_failure_backs_off_then_succeeds(harness: Factory) -> None:
    h = harness(retry_base_delay=300)
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.upload_error = TransientError("network blip")

    report = h.service.run_once()
    video = only_video(h, "a.mp4")
    assert report.retried == 1 and video.status is VideoStatus.QUEUED and video.attempts == 1
    assert video.next_attempt_at == h.clock.now + timedelta(seconds=300)

    h.ig.upload_error = None
    h.clock.advance(seconds=60)
    h.service.run_once()  # still backing off
    assert only_video(h, "a.mp4").status is VideoStatus.QUEUED

    h.clock.advance(seconds=300)
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.PUBLISHED and video.instagram_media_id


def test_backoff_doubles_each_attempt(harness: Factory) -> None:
    h = harness(retry_base_delay=100, max_attempts=10)
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = TransientError("down")
    delays = []
    for _ in range(3):
        h.service.run_once()
        video = only_video(h, "a.mp4")
        delays.append((video.next_attempt_at - h.clock.now).total_seconds())  # type: ignore[operator]
        h.clock.advance(seconds=delays[-1])
    assert delays == [100, 200, 400]


def test_gives_up_after_max_attempts_and_can_be_requeued(harness: Factory) -> None:
    h = harness(max_attempts=2, retry_base_delay=10)
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = TransientError("down")
    h.service.run_once()
    h.clock.advance(seconds=10)
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.FAILED and video.attempts == 2
    assert len(h.db.recent_failures()) == 2  # every failed attempt is recorded

    h.service.run_once()  # failed videos are not retried automatically
    assert only_video(h, "a.mp4").attempts == 2

    h.ig.create_error = None
    assert h.db.requeue_failed(h.clock.now) == 1
    h.service.run_once()
    assert only_video(h, "a.mp4").status is VideoStatus.PUBLISHED


def test_unexpected_exception_does_not_crash_the_service(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = ZeroDivisionError("bug")  # type: ignore[assignment]
    h.service.run_once()  # must not raise
    assert only_video(h, "a.mp4").status is VideoStatus.QUEUED


def test_container_expiry_clears_container_so_next_attempt_starts_fresh(harness: Factory) -> None:
    h = harness(retry_base_delay=10)
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.ready_error = ContainerExpiredError("expired")
    h.service.run_once()
    assert only_video(h, "a.mp4").container_id is None


def test_other_permanent_error_marks_failed_without_retry(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = PermanentError("bad parameter")
    h.service.run_once()
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.FAILED and video.attempts == 0


# ------------------------------------------------------------ rate limits etc.
def test_rate_limit_pauses_pipeline_without_consuming_an_attempt(harness: Factory) -> None:
    h = harness()
    for name in ("a.mp4", "b.mp4"):
        h.drive.add_video(name)
    h.set_captions(("a.mp4", "x", ""), ("b.mp4", "y", ""))
    h.ig.create_error = RateLimitError("slow down", retry_after=600)

    h.service.run_once()
    a, b = only_video(h, "a.mp4"), only_video(h, "b.mp4")
    assert a.status is VideoStatus.QUEUED and a.attempts == 0 and b.status is VideoStatus.QUEUED
    assert h.ig.created == []  # b was not even tried after the limit was hit
    assert h.db.get_state(PAUSE_KEY)

    h.ig.create_error = None
    h.clock.advance(seconds=300)
    h.service.run_once()
    assert h.ig.created == []  # still paused

    h.clock.advance(seconds=301)
    h.service.run_once()
    assert len(h.ig.created) == 2


def test_pause_survives_a_restart(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = RateLimitError("slow down", retry_after=600)
    h.service.run_once()
    h.ig.create_error = None

    restarted = harness()  # new service objects, same database
    restarted.service.run_once()
    assert h.ig.created == []


def test_auth_error_pauses_and_keeps_video_queued(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.create_error = AuthError("token expired")
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.QUEUED and video.attempts == 0 and h.db.get_state(PAUSE_KEY)


def test_auth_error_on_quota_check_pauses(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.quota_error = AuthError("bad token")
    h.service.run_once()
    assert h.ig.created == [] and h.db.get_state(PAUSE_KEY)


def test_exhausted_publishing_quota_pauses(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.quota = Quota(used=50, total=50)
    h.service.run_once()
    assert h.ig.created == [] and h.db.get_state(PAUSE_KEY)
    assert only_video(h, "a.mp4").status is VideoStatus.QUEUED


def test_quota_check_failure_does_not_block_publishing(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.ig.quota_error = TransientError("quota endpoint flaky")
    h.service.run_once()
    assert only_video(h, "a.mp4").status is VideoStatus.PUBLISHED


def test_drive_scan_failure_does_not_crash_and_publishing_continues(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.service.run_once()  # a.mp4 published

    def boom() -> list:  # type: ignore[type-arg]
        raise TransientError("Drive is down")

    h.drive.list_pending_videos = boom  # type: ignore[method-assign]
    h.service.run_once()  # must not raise


def test_deleted_drive_folder_invalidates_layout(harness: Factory) -> None:
    h = harness()
    invalidated = []
    h.drive.invalidate_layout = lambda: invalidated.append(True)  # type: ignore[method-assign]

    def gone() -> list:  # type: ignore[type-arg]
        raise NotFoundError("pending/ vanished")

    h.drive.list_pending_videos = gone  # type: ignore[method-assign]
    h.service.run_once()
    assert invalidated == [True]


# ------------------------------------------------------------------ Drive move
def test_failed_drive_move_keeps_post_and_retries_the_move_later(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.drive.move_error = TransientError("Drive hiccup")

    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.PUBLISHED and not video.drive_moved
    assert h.db.recent_failures()[0]["stage"] == "drive_move"

    h.drive.move_error = None
    h.service.run_once()
    assert only_video(h, "a.mp4").drive_moved
    assert len(h.ig.created) == 1  # the move retry never re-posts


def test_move_of_vanished_file_is_marked_done(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    h.drive.move_error = NotFoundError("gone")
    h.service.run_once()
    assert only_video(h, "a.mp4").drive_moved


# --------------------------------------------------------------- crash recovery
def _interrupted(h: Harness, container_status: ContainerStatus | None, *, size: int | None = None):  # type: ignore[no-untyped-def]
    """Create a video that was mid-upload when the process died."""
    f = h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    vid = h.db.insert_video(
        drive_file_id=f.id, filename=f.name, md5=f.md5, size_bytes=size or f.size, caption="x",
        status=VideoStatus.QUEUED, now=h.clock.now,
    )
    assert vid is not None
    h.db.mark_processing(vid, h.clock.now)
    h.db.set_container(vid, "old-container", h.clock.now)
    if container_status is not None:
        h.ig.container_statuses["old-container"] = container_status
    return vid


def test_crash_after_instagram_finished_processing_just_publishes_existing_container(harness: Factory) -> None:
    h = harness()
    _interrupted(h, ContainerStatus("FINISHED"))
    h.service.run_once()
    assert h.ig.created == [] and h.ig.published == ["old-container"]  # no second upload
    assert only_video(h, "a.mp4").status is VideoStatus.PUBLISHED


def test_crash_after_publish_does_not_post_twice(harness: Factory) -> None:
    h = harness()
    h.ig.recent_reel_id = "recovered-media-id"
    _interrupted(h, ContainerStatus("PUBLISHED"))
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert h.ig.created == [] and h.ig.published == []  # nothing posted again
    assert video.status is VideoStatus.PUBLISHED and video.instagram_media_id == "recovered-media-id"


def test_crash_after_publish_without_recoverable_media_id_still_does_not_repost(harness: Factory) -> None:
    h = harness()
    _interrupted(h, ContainerStatus("PUBLISHED"))
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert h.ig.published == [] and video.status is VideoStatus.PUBLISHED
    assert video.instagram_media_id is None and "could not be recovered" in (video.last_error or "")


def test_crash_with_complete_upload_waits_for_processing_then_publishes(harness: Factory) -> None:
    h = harness()
    size = 100
    _interrupted(h, ContainerStatus("IN_PROGRESS", bytes_transferred=size), size=size)
    h.service.run_once()
    assert h.ig.created == [] and h.ig.published == ["old-container"]


def test_crash_with_partial_upload_starts_over_with_fresh_container(harness: Factory) -> None:
    h = harness()
    _interrupted(h, ContainerStatus("IN_PROGRESS", bytes_transferred=10), size=100)
    h.service.run_once()
    assert len(h.ig.created) == 1 and h.ig.published == ["c1"]


def test_crash_with_errored_container_starts_over(harness: Factory) -> None:
    h = harness()
    _interrupted(h, ContainerStatus("ERROR"))
    h.service.run_once()
    assert len(h.ig.created) == 1 and h.ig.published == ["c1"]


def test_container_id_is_saved_before_the_upload_begins(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    seen: dict[str, str | None] = {}

    def failing_upload(container, path):  # type: ignore[no-untyped-def]
        seen["container_in_db"] = only_video(h, "a.mp4").container_id
        raise TransientError("died mid-upload")

    h.ig.upload_video = failing_upload  # type: ignore[method-assign]
    h.service.run_once()
    assert seen["container_in_db"] == "c1"


# ------------------------------------------------------------------ scheduling
def sched(h_factory: Factory, per_day: int = 3) -> Harness:
    return h_factory(posts_per_day=per_day, posting_window_start=time(9, 0), posting_window_end=time(21, 0))


def test_scheduling_assigns_evenly_spaced_slots_in_fifo_order(harness: Factory) -> None:
    h = sched(harness)  # clock = 12:00 UTC -> slots 13:00, 17:00, next day 09:00
    for name in ("a.mp4", "b.mp4", "c.mp4"):
        h.drive.add_video(name)
    h.set_captions(*((n, n, "") for n in ("a.mp4", "b.mp4", "c.mp4")))
    h.service.run_once()
    slots = [only_video(h, n).scheduled_for for n in ("a.mp4", "b.mp4", "c.mp4")]
    assert slots == [
        datetime(2026, 11, 16, 13, 0, tzinfo=UTC),
        datetime(2026, 11, 16, 17, 0, tzinfo=UTC),
        datetime(2026, 11, 17, 9, 0, tzinfo=UTC),
    ]
    assert h.ig.created == []  # nothing is due yet


def test_scheduled_videos_post_one_per_slot_not_before(harness: Factory) -> None:
    h = sched(harness)
    for name in ("a.mp4", "b.mp4"):
        h.drive.add_video(name)
    h.set_captions(("a.mp4", "a", ""), ("b.mp4", "b", ""))
    h.service.run_once()

    h.clock.advance(minutes=59)  # 12:59
    h.service.run_once()
    assert h.ig.created == []

    h.clock.advance(minutes=2)  # 13:01 -> first slot
    h.service.run_once()
    assert h.ig.created == ["a"]

    h.clock.advance(hours=1)  # 14:01, second slot is 17:00
    h.service.run_once()
    assert h.ig.created == ["a"]

    h.clock.advance(hours=3)  # 17:01
    h.service.run_once()
    assert h.ig.created == ["a", "b"]


def test_late_video_gets_next_free_slot_after_existing_queue(harness: Factory) -> None:
    h = sched(harness, per_day=2)  # slots 09:00, 15:00
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""), ("b.mp4", "b", ""))
    h.service.run_once()
    first = only_video(h, "a.mp4").scheduled_for
    h.drive.add_video("b.mp4")
    h.service.run_once()
    second = only_video(h, "b.mp4").scheduled_for
    assert second is not None and first is not None and second > first


def test_queue_survives_restart_with_same_schedule(harness: Factory) -> None:
    h = sched(harness)
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    before = only_video(h, "a.mp4").scheduled_for

    restarted = sched(harness)  # brand-new service on the same database
    restarted.service.recover_interrupted()
    assert only_video(h, "a.mp4").scheduled_for == before
    h.clock.advance(hours=2)
    restarted.service.run_once()
    assert h.ig.created == ["a"]


def test_overdue_videos_after_downtime_are_respaced_not_burst(harness: Factory) -> None:
    h = sched(harness)
    for name in ("a.mp4", "b.mp4", "c.mp4"):
        h.drive.add_video(name)
    h.set_captions(*((n, n, "") for n in ("a.mp4", "b.mp4", "c.mp4")))
    h.service.run_once()  # slots: 13:00, 17:00, +1d 09:00

    h.clock.advance(days=3)  # long outage: all three are now overdue
    h.service.run_once()
    assert h.ig.created == ["a.mp4"]  # only the oldest goes out right away

    later = [only_video(h, n).scheduled_for for n in ("b.mp4", "c.mp4")]
    assert all(s is not None and s > h.clock.now for s in later) and later[0] < later[1]  # type: ignore[operator]


def test_switching_from_immediate_to_scheduled_gives_existing_queue_slots(harness: Factory) -> None:
    h = harness()  # immediate mode
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.ig.quota = Quota(50, 50)  # exhausted, so it stays queued with no schedule
    h.service.run_once()
    assert only_video(h, "a.mp4").scheduled_for is None

    scheduled = sched(harness)
    scheduled.ig.quota = Quota(0, 50)
    scheduled.clock.advance(hours=2)  # clear the pause
    scheduled.service.run_once()
    assert only_video(h, "a.mp4").scheduled_for is not None


def test_immediate_mode_ignores_schedule(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    assert only_video(h, "a.mp4").scheduled_for is None and h.ig.created == ["a"]


# ------------------------------------------------------------------ main loop
def test_run_forever_cycles_then_stops_cleanly_on_request(harness: Factory) -> None:
    """Mirrors `docker stop`: the loop runs a cycle, then exits promptly when asked."""
    import threading

    from reels_bot.service import HEARTBEAT_KEY

    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "x", ""))
    # request_stop only sets a threading.Event, so it is safe to call from another thread
    # (the SQLite connection itself stays on this thread, as it does in production).
    timer = threading.Timer(0.3, h.service.request_stop)
    timer.start()
    h.service.run_forever()  # would block for POLLING_INTERVAL if stop were not honoured
    timer.cancel()
    assert only_video(h, "a.mp4").status is VideoStatus.PUBLISHED
    assert h.db.get_state(HEARTBEAT_KEY)


# --------------------------------------------------------------- caption footer
FOOTER = "See full video at YouTube channel in bio"


def test_every_post_carries_the_footer_between_caption_and_hashtags(harness: Factory) -> None:
    h = harness(caption_footer=FOOTER)
    h.drive.add_video("a.mp4")
    h.drive.add_video("b.mp4")
    h.set_captions(("a.mp4", "First", "#x #y"), ("b.mp4", "Second", ""))
    h.service.run_once()
    assert h.ig.created == [
        f"First\n\n{FOOTER}\n\n#x #y",
        f"Second\n\n{FOOTER}",
    ]


def test_video_without_csv_row_still_gets_the_footer_when_captions_are_optional(harness: Factory) -> None:
    h = harness(caption_footer=FOOTER, require_caption=False)
    h.drive.add_video("c.mp4")
    h.service.run_once()
    assert h.ig.created == [FOOTER]


def test_footer_is_kept_when_the_caption_is_edited_after_queueing(harness: Factory) -> None:
    h = harness(caption_footer=FOOTER, posts_per_day=1, posting_window_start=time(9, 0), posting_window_end=time(21, 0))
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "old", ""))
    h.service.run_once()
    h.set_captions(("a.mp4", "new text", "#t"))
    h.clock.advance(days=1)
    h.service.run_once()
    assert h.ig.created == [f"new text\n\n{FOOTER}\n\n#t"]


# ------------------------------------------------------------- never reposting
def fresh_database_harness(h: Harness, make_settings: Callable[..., object], **overrides: object) -> Harness:
    """Same Drive and Instagram, but a brand-new empty database: i.e. the SQLite file was lost."""
    return Harness(make_settings(**overrides), Database(":memory:"), h.drive, h.ig, h.clock)  # type: ignore[arg-type]


def test_same_videos_are_not_reposted_on_every_cycle_even_if_the_drive_move_keeps_failing(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.drive.add_video("b.mp4")
    h.set_captions(("a.mp4", "a", ""), ("b.mp4", "b", ""))
    h.drive.move_error = TransientError("Drive keeps failing")  # files stay in pending/ forever
    for _ in range(6):
        h.service.run_once()
        h.clock.advance(minutes=15)
    assert h.ig.created == ["a", "b"]  # each posted exactly once across six cycles
    assert len(h.drive.pending) == 2  # ...even though both are still sitting in pending/


def test_published_file_is_stamped_in_drive_before_it_is_moved(harness: Factory) -> None:
    h = harness()
    f = h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    stamped = h.drive.uploaded[f.id]  # it was moved...
    assert stamped.app_properties[STAMP_MEDIA_ID_KEY] == "media-c1"  # ...and carries proof of the post
    assert stamped.app_properties[STAMP_POSTED_AT_KEY] == "2026-11-16T12:00:00Z"


def test_stamp_survives_a_failed_move_so_the_file_in_pending_is_still_recognised(harness: Factory) -> None:
    h = harness()
    f = h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.drive.move_error = TransientError("nope")
    h.service.run_once()
    assert f.id in h.drive.pending
    assert h.drive.pending[f.id].app_properties[STAMP_MEDIA_ID_KEY] == "media-c1"


def test_lost_database_does_not_repost_files_left_in_pending(harness: Factory, make_settings: Callable[..., object]) -> None:
    """Worst case: the SQLite file is wiped and the Drive move had failed, so the file is still in pending/."""
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.drive.move_error = TransientError("Drive hiccup")
    h.service.run_once()
    assert h.ig.created == ["a"]

    rebuilt = fresh_database_harness(h, make_settings)  # database lost
    rebuilt.service.run_once()
    assert h.ig.created == ["a"]  # NOT posted a second time
    video = only_video(rebuilt, "a.mp4")
    assert video.status is VideoStatus.PUBLISHED and video.instagram_media_id == "media-c1"  # history recovered
    assert not video.drive_moved

    h.drive.move_error = None  # Drive recovers: the re-imported record is tidied into uploaded/
    rebuilt.service.run_once()
    assert only_video(rebuilt, "a.mp4").drive_moved and h.ig.created == ["a"]


def test_lost_database_does_not_repost_a_copy_of_something_already_in_uploaded(harness: Factory, make_settings: Callable[..., object]) -> None:
    h = harness()
    h.drive.add_video("a.mp4", md5="SAME")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()  # posted and moved into uploaded/
    assert h.ig.created == ["a"]

    rebuilt = fresh_database_harness(h, make_settings)  # database lost
    h.drive.add_video("a.mp4", md5="SAME")  # the same video is dropped into pending/ again
    rebuilt.service.run_once()
    assert h.ig.created == ["a"]
    video = only_video(rebuilt, "a.mp4")
    assert video.status is VideoStatus.DUPLICATE and "uploaded/" in (video.last_error or "")


def test_history_already_in_uploaded_blocks_the_same_content_under_a_new_name(harness: Factory) -> None:
    h = harness()
    h.drive.add_uploaded("posted_last_month.mp4", md5="OLD")
    h.drive.add_video("renamed_copy.mp4", md5="OLD")
    h.set_captions(("renamed_copy.mp4", "x", ""))
    h.service.run_once()
    assert h.ig.created == []
    assert only_video(h, "renamed_copy.mp4").status is VideoStatus.DUPLICATE


def test_a_genuinely_new_video_is_not_blocked_by_the_uploaded_history(harness: Factory) -> None:
    h = harness()
    h.drive.add_uploaded("old.mp4", md5="OLD")
    h.drive.add_video("new.mp4", md5="NEW")
    h.set_captions(("new.mp4", "fresh", ""))
    h.service.run_once()
    assert h.ig.created == ["fresh"]


def test_if_uploaded_folder_cannot_be_checked_nothing_is_queued_or_posted(harness: Factory) -> None:
    """Fail closed: never post a file we could not verify against what was already posted."""
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.drive.uploaded_list_error = TransientError("Drive is down")
    h.service.run_once()  # must not raise
    assert h.ig.created == [] and _all(h.db) == []

    h.drive.uploaded_list_error = None
    h.service.run_once()
    assert h.ig.created == ["a"]


def test_uploaded_folder_is_only_listed_when_there_is_something_new_to_check(harness: Factory) -> None:
    h = harness()
    h.service.run_once()  # nothing in pending/
    assert h.drive.uploaded_list_calls == 0

    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    assert h.drive.uploaded_list_calls == 1

    h.service.run_once()  # a.mp4 was moved; nothing new
    h.service.run_once()
    assert h.drive.uploaded_list_calls == 1


def test_failure_to_stamp_does_not_block_the_post_or_the_move(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4")
    h.set_captions(("a.mp4", "a", ""))
    h.drive.stamp_error = TransientError("cannot write properties")
    h.service.run_once()
    video = only_video(h, "a.mp4")
    assert video.status is VideoStatus.PUBLISHED and video.drive_moved


def test_stamped_copy_of_content_the_database_already_has_is_marked_duplicate(harness: Factory) -> None:
    h = harness()
    h.drive.add_video("a.mp4", md5="X")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    copy = h.drive.add_video("copy.mp4", md5="X")
    h.drive.pending[copy.id] = dataclasses.replace(
        copy, app_properties={STAMP_MEDIA_ID_KEY: "m-old", STAMP_POSTED_AT_KEY: "2026-01-01T00:00:00Z"}
    )
    h.service.run_once()
    assert h.ig.created == ["a"]
    assert only_video(h, "copy.mp4").status is VideoStatus.DUPLICATE


def test_republishing_is_possible_on_purpose_by_removing_the_old_copy_from_uploaded(harness: Factory) -> None:
    """The guard is about accidents. Deleting the old file from uploaded/ is the deliberate way to repost."""
    h = harness()
    h.drive.add_video("a.mp4", md5="SAME")
    h.set_captions(("a.mp4", "a", ""))
    h.service.run_once()
    h.drive.uploaded.clear()  # operator removes the old copy from uploaded/
    h.db._conn.execute("DELETE FROM videos")  # noqa: SLF001 - and resets history
    h.drive.add_video("a.mp4", md5="SAME")
    h.service.run_once()
    assert h.ig.created == ["a", "a"]
