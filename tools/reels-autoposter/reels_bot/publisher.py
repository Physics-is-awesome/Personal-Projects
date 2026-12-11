"""Publishes ONE video: Drive download -> Instagram upload -> publish.

This is where double-posting is prevented. The container id is written to
SQLite *before* the upload starts, so if the process dies mid-way the next
attempt can look at the container's real state instead of blindly posting again:

======================  =====================================================
Container status        What the next attempt does
======================  =====================================================
``PUBLISHED``           Already live -> recover the media id, do NOT post again
``FINISHED``            Processed but not published -> just publish it
``IN_PROGRESS``         Wait for processing (unless the upload was incomplete)
``ERROR``/``EXPIRED``   Discard the container and start over with a fresh one
======================  =====================================================
"""

from __future__ import annotations

import logging
import tempfile
from collections.abc import Callable
from datetime import datetime
from pathlib import Path

from .captions import CaptionStore
from .config import Settings
from .db import Database
from .errors import AuthError, PermanentError
from .models import DriveFile, PublishResult, VideoRecord
from .protocols import DriveGateway, InstagramGateway
from .timeutil import utc_now
from .validation import check_mp4_file

log = logging.getLogger(__name__)


class ReelPublisher:
    """Runs the download/upload/publish pipeline for a single :class:`VideoRecord`."""

    def __init__(
        self,
        settings: Settings,
        db: Database,
        drive: DriveGateway,
        instagram: InstagramGateway,
        captions: CaptionStore | None = None,
        *,
        clock: Callable[[], datetime] = utc_now,
    ) -> None:
        self._settings = settings
        self._db = db
        self._drive = drive
        self._ig = instagram
        self._captions = captions
        self._clock = clock

    # ----------------------------------------------------------------- caption
    def _final_caption(self, video: VideoRecord) -> str:
        """Prefer the *current* captions.csv row (it may have been fixed after queueing)."""
        if self._captions is not None:
            composed = self._captions.render_for(video.filename)
            if composed is not None:
                return composed.text
        return video.caption

    # ------------------------------------------------------------------- entry
    def publish(self, video: VideoRecord) -> PublishResult:
        """Publish ``video`` and return the Instagram media id.

        Raises the project's error types; the service decides what each means.
        """
        caption = self._final_caption(video)
        if caption != video.caption:
            self._db.set_caption(video.id, caption, self._clock())
            video = self._db.get(video.id) or video

        if video.container_id:
            resumed = self._resume(video, caption)
            if resumed is not None:
                return resumed
            video = self._db.get(video.id) or video  # container cleared by _resume

        return self._fresh_upload(video, caption)

    # ------------------------------------------------------------------ resume
    def _resume(self, video: VideoRecord, caption: str) -> PublishResult | None:
        """Continue from an existing container. Returns ``None`` to signal "start fresh"."""
        container_id = video.container_id
        assert container_id is not None
        log.info("resuming from existing container", extra={"video_id": video.id, "container_id": container_id})

        try:
            status = self._ig.get_container_status(container_id)
        except AuthError:
            raise
        except PermanentError as exc:
            log.warning(
                "stored container is unusable; starting fresh",
                extra={"video_id": video.id, "container_id": container_id, "error": str(exc)},
            )
            self._db.set_container(video.id, None, self._clock())
            return None

        code = status.status_code
        if code == "PUBLISHED":
            media_id = self._ig.find_recent_reel(caption, since=video.created_at)
            note = None if media_id else "published on Instagram but the media id could not be recovered"
            log.warning(
                "container was already published; not posting again",
                extra={"video_id": video.id, "media_id": media_id},
            )
            return PublishResult(media_id=media_id, note=note or "recovered after interruption")
        if code == "FINISHED":
            return PublishResult(media_id=self._ig.publish_container(container_id))
        if code == "IN_PROGRESS":
            incomplete = (
                status.bytes_transferred is not None
                and video.size_bytes is not None
                and status.bytes_transferred < video.size_bytes
            )
            if not incomplete:
                self._ig.wait_until_ready(container_id)
                return PublishResult(media_id=self._ig.publish_container(container_id))
            log.warning("previous upload was incomplete; starting fresh", extra={"video_id": video.id})

        # ERROR, EXPIRED, incomplete upload, or an unrecognised status: discard and start over.
        self._db.set_container(video.id, None, self._clock())
        return None

    # ------------------------------------------------------------------- fresh
    def _fresh_upload(self, video: VideoRecord, caption: str) -> PublishResult:
        drive_file = DriveFile(
            id=video.drive_file_id,
            name=video.filename,
            mime_type="video/mp4",
            size=video.size_bytes,
            md5=video.md5,
        )
        self._settings.work_dir.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(prefix="reel-", dir=self._settings.work_dir) as tmp:
            local = Path(tmp) / f"{video.id}.mp4"
            self._drive.download_video(drive_file, local)
            check_mp4_file(local, self._settings.max_video_bytes)

            container = self._ig.create_container(caption)
            # Persist BEFORE uploading: this is what makes a crash recoverable.
            self._db.set_container(video.id, container.id, self._clock())
            self._ig.upload_video(container, local)
            self._ig.wait_until_ready(container.id)
            media_id = self._ig.publish_container(container.id)
        return PublishResult(media_id=media_id)
