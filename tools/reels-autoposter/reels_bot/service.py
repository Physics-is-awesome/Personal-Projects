"""The orchestration loop: scan Drive -> queue -> publish -> record -> move.

One *tick* does, in order:

1. **scan** Drive ``pending/`` for new ``.mp4`` files (every ``POLLING_INTERVAL``),
2. **reconcile** any published videos whose Drive move is still outstanding,
3. **process** every video that is due (immediately, or at its schedule slot).

All durable state lives in SQLite, so the loop can be killed at any point and
restarted without losing the queue or double-posting.

Never reposting. Five independent guards, so no single failure can cause a repost:

1. ``drive_file_id`` is unique in the database (a known Drive file is never re-queued).
2. Content hash (md5) is checked against queued/in-flight/published videos at registration...
3. ...and again right before publishing.
4. Published files are stamped in Drive (``appProperties``); a stamped file is never re-queued,
   even if the database was lost.
5. Files whose md5 matches something already in ``uploaded/`` are skipped, even if the database
   was lost or someone drops an old video back into ``pending/``.
"""

from __future__ import annotations

import logging
import threading
from collections.abc import Callable
from dataclasses import dataclass
from datetime import datetime, timedelta

from .captions import CaptionStore
from .config import Settings
from .db import Database
from .errors import (
    AuthError,
    ContainerExpiredError,
    InvalidVideoError,
    NotFoundError,
    PermanentError,
    RateLimitError,
    ReelsBotError,
    TransientError,
)
from .models import STAMP_MEDIA_ID_KEY, STAMP_POSTED_AT_KEY, DriveFile, VideoRecord, VideoStatus
from .protocols import DriveGateway, InstagramGateway
from .publisher import ReelPublisher
from .scheduler import next_slot_after
from .timeutil import from_iso, to_iso, utc_now
from .validation import check_drive_metadata, is_mp4_name

log = logging.getLogger(__name__)

PAUSE_KEY = "paused_until"  # survives restarts: global back-off after rate limits / auth errors
HEARTBEAT_KEY = "last_cycle_at"  # read by the `health` command
DEFAULT_RATE_LIMIT_PAUSE = 900  # seconds, when the API gives no Retry-After
AUTH_PAUSE = 900
QUOTA_PAUSE = 3600
MAX_PAUSE = 6 * 3600
IMMEDIATE_BATCH = 50  # max videos published per tick in immediate mode


@dataclass(slots=True)
class CycleReport:
    """What a single tick accomplished (used for logging and tests)."""

    discovered: int = 0
    published: int = 0
    failed: int = 0
    retried: int = 0


class ReelsService:
    """Coordinates Drive, Instagram and SQLite."""

    def __init__(
        self,
        settings: Settings,
        db: Database,
        drive: DriveGateway,
        instagram: InstagramGateway,
        publisher: ReelPublisher,
        captions: CaptionStore,
        *,
        clock: Callable[[], datetime] = utc_now,
        stop_event: threading.Event | None = None,
    ) -> None:
        self._settings = settings
        self._db = db
        self._drive = drive
        self._ig = instagram
        self._publisher = publisher
        self._captions = captions
        self._clock = clock
        self._stop = stop_event or threading.Event()
        self._warned: set[tuple[str, str]] = set()  # log "problem" messages once per file, not every scan

    # ------------------------------------------------------------ public control
    def request_stop(self) -> None:
        """Ask the loop to exit after the current video finishes (signal-handler safe)."""
        self._stop.set()

    def run_once(self) -> CycleReport:
        """A single scan + process pass (used by the ``once`` command and tests)."""
        self.recover_interrupted()
        return self._tick(scan=True)

    def run_forever(self) -> None:
        """Run until :meth:`request_stop` is called."""
        s = self._settings
        log.info(
            "service started",
            extra={
                "polling_interval_s": s.polling_interval,
                "mode": f"scheduled ({s.posts_per_day}/day)" if s.scheduling_enabled else "immediate",
                "drive_folder": s.google_drive_folder_id,
            },
        )
        self.recover_interrupted()
        next_scan = self._clock()
        while not self._stop.is_set():
            now = self._clock()
            scan = now >= next_scan
            if scan:
                next_scan = now + timedelta(seconds=s.polling_interval)
            self._tick(scan=scan)
            if self._stop.is_set():
                break
            self._stop.wait(self._seconds_until_wake(next_scan))
        log.info("service stopped")

    # ----------------------------------------------------------------- one tick
    def _tick(self, *, scan: bool) -> CycleReport:
        report = CycleReport()
        if scan:
            try:
                report.discovered = self.scan_drive(self._clock())
            except ReelsBotError as exc:
                log.error("Drive scan failed", extra={"error": str(exc), "error_type": type(exc).__name__})
            except Exception:
                log.exception("unexpected error while scanning Drive")

        try:
            self.reconcile_drive_moves()
            self.process_due(self._clock(), report)
        except Exception:
            log.exception("unexpected error while processing the queue")

        self._db.set_state(HEARTBEAT_KEY, to_iso(self._clock()), self._clock())
        if report.discovered or report.published or report.failed or report.retried:
            log.info(
                "cycle complete",
                extra={
                    "discovered": report.discovered,
                    "published": report.published,
                    "failed": report.failed,
                    "will_retry": report.retried,
                },
            )
        return report

    def _seconds_until_wake(self, next_scan: datetime) -> float:
        """Sleep until the next scan, or sooner if a queued video becomes due first."""
        now = self._clock()
        wake = next_scan
        due = self._db.next_due_at(respect_schedule=self._settings.scheduling_enabled)
        if due is not None:
            paused = self._paused_until(now)
            candidate = max(due, paused) if paused else due
            wake = min(wake, candidate)
        return max(1.0, (wake - now).total_seconds())

    # --------------------------------------------------------------- recovery
    def recover_interrupted(self) -> None:
        """Re-queue videos left in ``processing`` by a crash. Their container id is kept for safe resume."""
        for video in self._db.interrupted():
            log.warning(
                "recovering interrupted upload",
                extra={"video_id": video.id, "file_name": video.filename, "container_id": video.container_id},
            )
            self._db.release(video.id, self._clock())

    # ------------------------------------------------------------- pause state
    def _paused_until(self, now: datetime) -> datetime | None:
        raw = self._db.get_state(PAUSE_KEY)
        if not raw:
            return None
        until = from_iso(raw)
        return until if until > now else None

    def _pause(self, now: datetime, seconds: float, reason: str) -> None:
        seconds = min(max(seconds, 1.0), MAX_PAUSE)
        until = now + timedelta(seconds=seconds)
        self._db.set_state(PAUSE_KEY, to_iso(until), now)
        log.warning("publishing paused", extra={"reason": reason, "until": to_iso(until)})

    # ------------------------------------------------------------------- scan
    def scan_drive(self, now: datetime) -> int:
        """Find new videos in Drive and register them. Returns how many were newly queued."""
        self._drive.ensure_layout()
        try:
            self._captions.refresh()
        except ReelsBotError as exc:
            # Not fatal: we keep serving the last good captions.csv.
            log.warning("could not refresh captions.csv", extra={"error": str(exc)})

        try:
            files = self._drive.list_pending_videos()
        except NotFoundError:
            self._drive.invalidate_layout()  # a folder was deleted/renamed: re-resolve next time
            raise

        queued = 0
        uploaded_md5s: set[str] | None = None  # fetched lazily: only when there is something new to check
        for file in files:
            if self._stop.is_set():
                break
            if self._db.get_by_drive_id(file.id) is not None:
                continue  # already known (queued, published, failed, ...)
            if uploaded_md5s is None and is_mp4_name(file.name):
                # Fail closed: if uploaded/ cannot be listed this raises, the scan is abandoned and
                # retried next cycle. We never queue a file we could not check against what was posted.
                uploaded_md5s = self._drive.list_uploaded_md5s()
            if self._register(file, now, uploaded_md5s or set()):
                queued += 1
        return queued

    def _warn_once(self, kind: str, file: DriveFile, message: str) -> None:
        key = (kind, file.id)
        if key not in self._warned:
            self._warned.add(key)
            log.warning(message, extra={"file_name": file.name, "drive_file_id": file.id})

    def _import_stamped(self, file: DriveFile, now: datetime) -> None:
        """Record a file that Drive says was already published, instead of posting it again.

        This is what protects against a lost/reset database (or a failed Drive move): the file is
        still in ``pending/``, the local history is gone, but the file carries its own "posted" stamp.
        """
        raw_id = file.app_properties.get(STAMP_MEDIA_ID_KEY, "")
        media_id = None if raw_id in ("", "unknown") else raw_id
        posted_at = now
        raw_when = file.app_properties.get(STAMP_POSTED_AT_KEY)
        if raw_when:
            try:
                posted_at = from_iso(raw_when)
            except ValueError:
                pass

        twin = self._db.find_duplicate(file.md5, statuses=(VideoStatus.PUBLISHED,))
        if twin is not None:  # the DB already records this content as published (e.g. a copy of the file)
            self._db.insert_video(
                drive_file_id=file.id,
                filename=file.name,
                md5=file.md5,
                size_bytes=file.size,
                caption="",
                status=VideoStatus.DUPLICATE,
                now=now,
                last_error=f"Drive stamp says already posted; same content as video #{twin.id} ({twin.filename})",
            )
        else:
            self._db.insert_video(
                drive_file_id=file.id,
                filename=file.name,
                md5=file.md5,
                size_bytes=file.size,
                caption="",
                status=VideoStatus.PUBLISHED,
                now=now,
                instagram_media_id=media_id,
                uploaded_at=posted_at,
                drive_moved=False,  # reconcile_drive_moves() will now move it to uploaded/
                last_error="re-imported from Drive stamp; not posted again",
            )
        log.warning(
            "file was already posted according to its Drive stamp; NOT posting it again",
            extra={"file_name": file.name, "media_id": media_id, "posted_at": to_iso(posted_at)},
        )

    def _register(self, file: DriveFile, now: datetime, uploaded_md5s: set[str] | None = None) -> bool:
        """Validate a newly seen Drive file and insert it. Returns ``True`` if it was queued."""
        s = self._settings

        if not is_mp4_name(file.name):
            self._warn_once("not-mp4", file, "ignoring non-.mp4 file in pending/")
            return False

        # Guard 4: the file itself says it was posted (survives losing the database).
        if STAMP_MEDIA_ID_KEY in file.app_properties:
            self._import_stamped(file, now)
            return False

        try:
            check_drive_metadata(file, s.max_video_bytes)
        except InvalidVideoError as exc:
            self._db.insert_video(
                drive_file_id=file.id,
                filename=file.name,
                md5=file.md5,
                size_bytes=file.size,
                caption="",
                status=VideoStatus.INVALID,
                now=now,
                last_error=str(exc),
            )
            log.error("invalid video", extra={"file_name": file.name, "error": str(exc)})
            return False

        duplicate = self._db.find_duplicate(file.md5)
        if duplicate is not None:
            self._db.insert_video(
                drive_file_id=file.id,
                filename=file.name,
                md5=file.md5,
                size_bytes=file.size,
                caption="",
                status=VideoStatus.DUPLICATE,
                now=now,
                last_error=f"same content as video #{duplicate.id} ({duplicate.filename}, {duplicate.status})",
            )
            log.warning(
                "duplicate video skipped",
                extra={"file_name": file.name, "duplicate_of": duplicate.id, "duplicate_status": str(duplicate.status)},
            )
            return False

        # Guard 5: identical content is already sitting in uploaded/ (survives losing the database,
        # and catches someone dropping a copy of an old video back into pending/).
        if file.md5 and uploaded_md5s and file.md5 in uploaded_md5s:
            self._db.insert_video(
                drive_file_id=file.id,
                filename=file.name,
                md5=file.md5,
                size_bytes=file.size,
                caption="",
                status=VideoStatus.DUPLICATE,
                now=now,
                last_error="same content is already in the uploaded/ folder",
            )
            log.warning(
                "duplicate video skipped: identical file already in uploaded/",
                extra={"file_name": file.name, "drive_file_id": file.id},
            )
            return False

        entry = self._captions.lookup(file.name)
        if entry is None and s.require_caption:
            self._warn_once(
                "no-caption", file, f"no row in {s.captions_filename} for this video; waiting (REQUIRE_CAPTION=true)"
            )
            return False  # not stored: re-evaluated on the next scan, after the CSV is updated

        # Caption text + footer + hashtags. With no CSV row (REQUIRE_CAPTION=false) it is just the footer.
        composed = self._captions.compose(entry)
        caption = composed.text
        for warning in composed.warnings:
            log.warning(warning, extra={"file_name": file.name})

        scheduled_for = self._next_slot(now) if s.scheduling_enabled else None
        video_id = self._db.insert_video(
            drive_file_id=file.id,
            filename=file.name,
            md5=file.md5,
            size_bytes=file.size,
            caption=caption,
            status=VideoStatus.QUEUED,
            now=now,
            scheduled_for=scheduled_for,
        )
        if video_id is None:
            return False
        log.info(
            "video queued",
            extra={
                "video_id": video_id,
                "file_name": file.name,
                "scheduled_for": to_iso(scheduled_for) if scheduled_for else "asap",
            },
        )
        return True

    # ------------------------------------------------------------- scheduling
    def _next_slot(self, now: datetime) -> datetime:
        """The slot after everything already queued (keeps strict FIFO order)."""
        cfg = self._settings.schedule
        assert cfg is not None
        latest = self._db.latest_scheduled_for()
        return next_slot_after(cfg, max(now, latest) if latest else now)

    def _schedule_unscheduled(self, now: datetime) -> None:
        """Give slots to queued videos that have none (e.g. after switching from immediate mode)."""
        for video in self._db.unscheduled_queued():
            self._db.reschedule(video.id, self._next_slot(now), now)

    def _replan_if_overdue(self, now: datetime) -> None:
        """After downtime, several videos may all be overdue. Publish the oldest now and
        re-space the rest on future slots instead of posting a burst."""
        cfg = self._settings.schedule
        assert cfg is not None
        if len(self._db.overdue_scheduled(now)) <= 1:
            return
        queue = self._db.queued_in_order()
        after = now
        for video in queue[1:]:
            slot = next_slot_after(cfg, after)
            self._db.reschedule(video.id, slot, now)
            after = slot
        log.warning("several videos were overdue; re-spaced them onto upcoming slots", extra={"count": len(queue) - 1})

    # ------------------------------------------------------------- processing
    def process_due(self, now: datetime, report: CycleReport) -> None:
        """Publish whatever is due (everything in immediate mode; one per tick when scheduled)."""
        if self._paused_until(now):
            return
        scheduled = self._settings.scheduling_enabled
        if scheduled:
            self._schedule_unscheduled(now)
            self._replan_if_overdue(now)

        batch = self._db.due_videos(now, respect_schedule=scheduled, limit=1 if scheduled else IMMEDIATE_BATCH)
        for video in batch:
            if self._stop.is_set():
                break
            if not self._quota_available():
                break
            if not self._process_one(video, report):
                break

    def _quota_available(self) -> bool:
        now = self._clock()
        try:
            quota = self._ig.get_publishing_quota()
        except AuthError as exc:
            log.critical("Instagram rejected our credentials: refresh INSTAGRAM_ACCESS_TOKEN", extra={"error": str(exc)})
            self._pause(now, AUTH_PAUSE, "instagram authentication failed")
            return False
        except RateLimitError as exc:
            self._pause(now, exc.retry_after or DEFAULT_RATE_LIMIT_PAUSE, "rate limited while checking quota")
            return False
        except ReelsBotError as exc:
            log.warning("could not read publishing quota; continuing", extra={"error": str(exc)})
            return True
        if quota is not None and quota.used >= quota.total:
            self._pause(now, QUOTA_PAUSE, f"Instagram publishing quota exhausted ({quota.used}/{quota.total})")
            return False
        return True

    def _process_one(self, video: VideoRecord, report: CycleReport) -> bool:
        """Publish one video. Returns ``False`` if the whole pipeline should stop for now."""
        now = self._clock()

        # Belt and braces: never publish content that is already live.
        duplicate = self._db.find_duplicate(video.md5, exclude_id=video.id, statuses=(VideoStatus.PUBLISHED,))
        if duplicate is not None:
            message = f"same content as published video #{duplicate.id} ({duplicate.filename})"
            self._db.record_failure(
                video.id, stage="dedupe", error_type="DuplicateUploadError", message=message, retryable=False, now=now
            )
            self._db.set_terminal(video.id, VideoStatus.DUPLICATE, message, now)
            log.warning("duplicate video skipped", extra={"video_id": video.id, "file_name": video.filename})
            return True

        self._db.mark_processing(video.id, now)
        log.info("publishing video", extra={"video_id": video.id, "file_name": video.filename, "attempt": video.attempts + 1})

        try:
            result = self._publisher.publish(video)
        except RateLimitError as exc:
            self._db.release(video.id, self._clock())  # not the video's fault: no attempt is consumed
            self._pause(now, exc.retry_after or DEFAULT_RATE_LIMIT_PAUSE, "rate limited")
            return False
        except AuthError as exc:
            self._db.release(video.id, self._clock())
            log.critical("authentication/permission error: needs operator action", extra={"error": str(exc)})
            self._pause(now, AUTH_PAUSE, "authentication error")
            return False
        except InvalidVideoError as exc:
            self._fail_permanently(video, VideoStatus.INVALID, exc, report)
            return True
        except PermanentError as exc:
            self._fail_permanently(video, VideoStatus.FAILED, exc, report)
            return True
        except TransientError as exc:
            self._handle_transient(video, exc, report)
            return True
        except Exception as exc:  # a bug or an unforeseen error must not kill the service
            log.exception("unexpected error while publishing", extra={"video_id": video.id})
            self._handle_transient(video, TransientError(f"unexpected {type(exc).__name__}: {exc}"), report)
            return True

        done = self._clock()
        self._db.mark_published(video.id, result.media_id, done, note=result.note)
        report.published += 1
        log.info(
            "video published",
            extra={
                "video_id": video.id,
                "file_name": video.filename,
                "media_id": result.media_id,
                "uploaded_at": to_iso(done),
            },
        )
        self._move_to_uploaded(video.id, video.drive_file_id, video.filename)
        return True

    def _fail_permanently(self, video: VideoRecord, status: VideoStatus, exc: Exception, report: CycleReport) -> None:
        now = self._clock()
        self._db.record_failure(
            video.id, stage="publish", error_type=type(exc).__name__, message=str(exc), retryable=False, now=now
        )
        self._db.set_terminal(video.id, status, str(exc), now)
        report.failed += 1
        log.error(
            "video failed permanently",
            extra={"video_id": video.id, "file_name": video.filename, "status": str(status), "error": str(exc)},
        )

    def _handle_transient(self, video: VideoRecord, exc: TransientError, report: CycleReport) -> None:
        """Count the attempt, then either schedule a backed-off retry or give up."""
        s = self._settings
        now = self._clock()
        attempts = video.attempts + 1
        self._db.record_failure(
            video.id, stage="publish", error_type=type(exc).__name__, message=str(exc), retryable=True, now=now
        )
        if isinstance(exc, ContainerExpiredError):
            self._db.set_container(video.id, None, now)  # next attempt must create a fresh container

        if attempts >= s.max_attempts:
            message = f"gave up after {attempts} attempts: {exc}"
            self._db.set_terminal(video.id, VideoStatus.FAILED, message, now, attempts=attempts)
            report.failed += 1
            log.error("video failed permanently", extra={"video_id": video.id, "file_name": video.filename, "error": message})
            return

        delay = min(s.retry_base_delay * (2 ** (attempts - 1)), s.retry_max_delay)
        retry_at = now + timedelta(seconds=delay)
        self._db.schedule_retry(video.id, attempts=attempts, next_attempt_at=retry_at, error=str(exc), now=now)
        report.retried += 1
        log.warning(
            "attempt failed; will retry",
            extra={
                "video_id": video.id,
                "file_name": video.filename,
                "attempt": attempts,
                "max_attempts": s.max_attempts,
                "retry_at": to_iso(retry_at),
                "error": str(exc),
            },
        )

    # -------------------------------------------------------------- Drive moves
    def reconcile_drive_moves(self) -> None:
        """Retry moves that failed after a successful publish (the post is never rolled back)."""
        for video in self._db.published_unmoved():
            if self._stop.is_set():
                break
            self._move_to_uploaded(video.id, video.drive_file_id, video.filename)

    def _stamp_drive(self, video_id: int, drive_file_id: str, filename: str) -> None:
        """Best-effort "already posted" marker on the Drive file. Must never fail the cycle."""
        video = self._db.get(video_id)
        if video is None or video.uploaded_at is None:
            return
        try:
            self._drive.stamp_published(drive_file_id, video.instagram_media_id, video.uploaded_at)
        except NotFoundError:
            pass  # file is gone; the move step handles that
        except Exception as exc:
            log.warning(
                "could not stamp Drive file as posted (the database still has the record)",
                extra={"video_id": video_id, "file_name": filename, "error": str(exc)},
            )

    def _move_to_uploaded(self, video_id: int, drive_file_id: str, filename: str) -> None:
        # Stamp BEFORE moving: if we crash or the move fails, the file left in pending/ still
        # carries proof that it was posted.
        self._stamp_drive(video_id, drive_file_id, filename)
        try:
            self._drive.move_to_uploaded(drive_file_id)
        except NotFoundError:
            log.warning("file no longer exists in Drive; nothing to move", extra={"video_id": video_id, "file_name": filename})
            self._db.mark_moved(video_id, self._clock())
        except Exception as exc:  # includes ReelsBotError; the video IS published, so never fail the cycle
            self._db.record_failure(
                video_id,
                stage="drive_move",
                error_type=type(exc).__name__,
                message=str(exc),
                retryable=True,
                now=self._clock(),
            )
            log.warning(
                "could not move file to uploaded/; will retry next cycle",
                extra={"video_id": video_id, "file_name": filename, "error": str(exc)},
            )
        else:
            self._db.mark_moved(video_id, self._clock())
            log.info("moved to uploaded/", extra={"video_id": video_id, "file_name": filename})
