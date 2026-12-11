"""Shared fixtures: in-memory fakes for Drive and Instagram, plus a controllable clock."""

from __future__ import annotations

import dataclasses
import itertools
from collections.abc import Callable, Iterator
from datetime import UTC, datetime, timedelta
from pathlib import Path

import pytest

from reels_bot.captions import CaptionStore
from reels_bot.config import Settings
from reels_bot.db import Database
from reels_bot.models import (
    STAMP_MEDIA_ID_KEY,
    STAMP_POSTED_AT_KEY,
    Container,
    ContainerStatus,
    DriveFile,
    DriveLayout,
    Quota,
)
from reels_bot.publisher import ReelPublisher
from reels_bot.timeutil import to_iso
from reels_bot.service import ReelsService

# A minimal "MP4": 4-byte size + 'ftyp' box type, which is all validation checks.
MP4_BYTES = b"\x00\x00\x00\x18ftypmp42" + b"\x00" * 64


class FakeClock:
    """Manually advanced UTC clock."""

    def __init__(self, start: datetime) -> None:
        self.now = start

    def __call__(self) -> datetime:
        return self.now

    def advance(self, **kwargs: float) -> None:
        self.now += timedelta(**kwargs)


class FakeDrive:
    """In-memory stand-in for :class:`reels_bot.drive.DriveClient`."""

    def __init__(self) -> None:
        self.layout = DriveLayout("root", "pending", "uploaded")
        self.pending: dict[str, DriveFile] = {}
        self.uploaded: dict[str, DriveFile] = {}
        self.content: dict[str, bytes] = {}
        self.captions_csv: str | None = None
        self.move_error: Exception | None = None
        self.stamp_error: Exception | None = None
        self.uploaded_list_error: Exception | None = None
        self.uploaded_list_calls = 0
        self.moves: list[str] = []
        self._ids = itertools.count(1)

    # ---- test helpers
    def find(self, file_id: str) -> DriveFile:
        return self.pending.get(file_id) or self.uploaded[file_id]

    def add_uploaded(self, name: str, md5: str) -> DriveFile:
        """Put a file straight into uploaded/ (e.g. history from before the DB was lost)."""
        file_id = f"u{next(self._ids)}"
        file = DriveFile(file_id, name, "video/mp4", size=len(MP4_BYTES), md5=md5)
        self.uploaded[file_id] = file
        return file

    def add_video(self, name: str, *, data: bytes = MP4_BYTES, md5: str | None = None, mime: str = "video/mp4") -> DriveFile:
        file_id = f"f{next(self._ids)}"
        file = DriveFile(
            id=file_id,
            name=name,
            mime_type=mime,
            size=len(data),
            md5=md5 if md5 is not None else f"md5-{file_id}",
            created_time=f"2026-11-16T00:00:{file_id[1:].zfill(2)}Z",
        )
        self.pending[file_id] = file
        self.content[file_id] = data
        return file

    # ---- DriveGateway
    def ensure_layout(self) -> DriveLayout:
        return self.layout

    def invalidate_layout(self) -> None:
        pass

    def list_pending_videos(self) -> list[DriveFile]:
        return list(self.pending.values())

    def list_uploaded_md5s(self) -> set[str]:
        self.uploaded_list_calls += 1
        if self.uploaded_list_error is not None:
            raise self.uploaded_list_error
        return {f.md5 for f in self.uploaded.values() if f.md5}

    def stamp_published(self, file_id: str, media_id: str | None, when: datetime) -> None:
        if self.stamp_error is not None:
            raise self.stamp_error
        file = self.find(file_id)
        props = {**file.app_properties, STAMP_MEDIA_ID_KEY: media_id or "unknown", STAMP_POSTED_AT_KEY: to_iso(when)}
        updated = dataclasses.replace(file, app_properties=props)
        if file_id in self.pending:
            self.pending[file_id] = updated
        else:
            self.uploaded[file_id] = updated

    def find_captions_file(self) -> DriveFile | None:
        if self.captions_csv is None:
            return None
        return DriveFile("csv", "captions.csv", "text/csv", size=len(self.captions_csv), md5=str(hash(self.captions_csv)))

    def download_bytes(self, file: DriveFile) -> bytes:
        return (self.captions_csv or "").encode()

    def download_video(self, file: DriveFile, dest: Path) -> Path:
        dest.write_bytes(self.content[file.id])
        return dest

    def move_to_uploaded(self, file_id: str) -> None:
        if self.move_error is not None:
            raise self.move_error
        self.moves.append(file_id)
        if file_id in self.pending:
            self.uploaded[file_id] = self.pending.pop(file_id)


class FakeInstagram:
    """In-memory stand-in for :class:`reels_bot.instagram.InstagramClient`."""

    def __init__(self) -> None:
        self.quota: Quota | None = Quota(0, 50)
        self.quota_error: Exception | None = None
        self.create_error: Exception | None = None
        self.upload_error: Exception | None = None
        self.ready_error: Exception | None = None
        self.publish_error: Exception | None = None
        self.container_statuses: dict[str, ContainerStatus] = {}
        self.recent_reel_id: str | None = None
        # call log
        self.created: list[str] = []  # captions
        self.uploaded: list[str] = []  # container ids
        self.published: list[str] = []  # container ids
        self._ids = itertools.count(1)

    def get_publishing_quota(self) -> Quota | None:
        if self.quota_error is not None:
            raise self.quota_error
        return self.quota

    def create_container(self, caption: str) -> Container:
        if self.create_error is not None:
            raise self.create_error
        self.created.append(caption)
        n = next(self._ids)
        return Container(id=f"c{n}", upload_uri=f"https://rupload.example/c{n}")

    def upload_video(self, container: Container, path: Path) -> None:
        if self.upload_error is not None:
            raise self.upload_error
        self.uploaded.append(container.id)

    def get_container_status(self, container_id: str) -> ContainerStatus:
        return self.container_statuses.get(container_id, ContainerStatus("IN_PROGRESS"))

    def wait_until_ready(self, container_id: str) -> None:
        if self.ready_error is not None:
            raise self.ready_error

    def publish_container(self, container_id: str) -> str:
        if self.publish_error is not None:
            raise self.publish_error
        self.published.append(container_id)
        return f"media-{container_id}"

    def find_recent_reel(self, caption: str, since: datetime) -> str | None:
        return self.recent_reel_id


@pytest.fixture
def make_settings(tmp_path: Path) -> Callable[..., Settings]:
    def factory(**overrides: object) -> Settings:
        base: dict[str, object] = {
            "google_drive_folder_id": "root",
            "instagram_account_id": "1789",
            "instagram_access_token": "SECRET-TOKEN",
            "database_path": tmp_path / "reels.db",
            "work_dir": tmp_path / "work",
            "log_dir": tmp_path / "logs",
            "retry_base_delay": 300,
            # Off by default so tests can assert exact captions; footer tests turn it on explicitly.
            "caption_footer": "",
        }
        base.update(overrides)
        return Settings(**base)  # type: ignore[arg-type]

    return factory


@pytest.fixture
def clock() -> FakeClock:
    return FakeClock(datetime(2026, 11, 16, 12, 0, 0, tzinfo=UTC))


@pytest.fixture
def db() -> Iterator[Database]:
    database = Database(":memory:")
    yield database
    database.close()


@pytest.fixture
def drive() -> FakeDrive:
    d = FakeDrive()
    d.captions_csv = "filename,caption,hashtags\n"
    return d


@pytest.fixture
def ig() -> FakeInstagram:
    return FakeInstagram()


class Harness:
    """Wires a service together from fakes; exposed to tests as one object."""

    def __init__(self, settings: Settings, db: Database, drive: FakeDrive, ig: FakeInstagram, clock: FakeClock) -> None:
        self.settings = settings
        self.db = db
        self.drive = drive
        self.ig = ig
        self.clock = clock
        self.captions = CaptionStore(drive, footer=settings.caption_footer)
        self.publisher = ReelPublisher(settings, db, drive, ig, self.captions, clock=clock)
        self.service = ReelsService(settings, db, drive, ig, self.publisher, self.captions, clock=clock)

    def set_captions(self, *rows: tuple[str, str, str]) -> None:
        lines = ["filename,caption,hashtags"] + [f'{f},"{c}","{h}"' for f, c, h in rows]
        self.drive.captions_csv = "\n".join(lines) + "\n"


@pytest.fixture
def harness(make_settings: Callable[..., Settings], db: Database, drive: FakeDrive, ig: FakeInstagram, clock: FakeClock) -> Callable[..., Harness]:
    def factory(**settings_overrides: object) -> Harness:
        return Harness(make_settings(**settings_overrides), db, drive, ig, clock)

    return factory
