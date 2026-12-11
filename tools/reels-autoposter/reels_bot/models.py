"""Plain data containers shared between modules."""

from __future__ import annotations

from dataclasses import dataclass, field
from datetime import datetime
from enum import StrEnum

# Drive "appProperties" written onto a video file right after it is published. They live on the
# file itself, so even if the local database is lost the bot can tell the file was already posted.
STAMP_MEDIA_ID_KEY = "ig_media_id"
STAMP_POSTED_AT_KEY = "ig_posted_at"


class VideoStatus(StrEnum):
    """Lifecycle of a video row in SQLite."""

    QUEUED = "queued"  # waiting for its turn (and/or its schedule slot)
    PROCESSING = "processing"  # an upload attempt is in flight (or was interrupted)
    PUBLISHED = "published"  # live on Instagram
    FAILED = "failed"  # attempt budget exhausted / permanent error; retry-failed can requeue
    INVALID = "invalid"  # the file itself is unusable; never retried automatically
    DUPLICATE = "duplicate"  # same content already uploaded; skipped


@dataclass(frozen=True, slots=True)
class DriveFile:
    """Subset of Drive file metadata that we care about."""

    id: str
    name: str
    mime_type: str
    size: int | None = None
    md5: str | None = None
    created_time: str | None = None
    modified_time: str | None = None
    #: Custom Drive properties (see STAMP_* keys). Excluded from equality/hash: it is a dict.
    app_properties: dict[str, str] = field(default_factory=dict, compare=False, hash=False)


@dataclass(frozen=True, slots=True)
class DriveLayout:
    """Resolved folder ids for the configured Drive structure."""

    root_id: str
    pending_id: str
    uploaded_id: str


@dataclass(frozen=True, slots=True)
class VideoRecord:
    """A row of the ``videos`` table."""

    id: int
    drive_file_id: str
    filename: str
    md5: str | None
    size_bytes: int | None
    caption: str
    status: VideoStatus
    scheduled_for: datetime | None
    attempts: int
    next_attempt_at: datetime | None
    container_id: str | None
    instagram_media_id: str | None
    uploaded_at: datetime | None
    drive_moved: bool
    last_error: str | None
    created_at: datetime
    updated_at: datetime


@dataclass(frozen=True, slots=True)
class Container:
    """An Instagram media container created for a resumable upload."""

    id: str
    upload_uri: str


@dataclass(frozen=True, slots=True)
class ContainerStatus:
    """Result of polling a container."""

    status_code: str  # IN_PROGRESS | FINISHED | PUBLISHED | ERROR | EXPIRED | ""
    status_message: str | None = None
    bytes_transferred: int | None = None


@dataclass(frozen=True, slots=True)
class Quota:
    """Instagram content-publishing quota usage."""

    used: int
    total: int


@dataclass(frozen=True, slots=True)
class PublishResult:
    """Outcome of a successful publish."""

    media_id: str | None
    note: str | None = None
