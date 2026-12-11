"""Cheap sanity checks for video files, before and after download."""

from __future__ import annotations

from pathlib import Path

from .errors import InvalidVideoError
from .models import DriveFile

MP4_MIME_TYPES = {"video/mp4", "application/octet-stream"}  # Drive sometimes labels mp4s generically


def is_mp4_name(name: str) -> bool:
    return name.lower().endswith(".mp4")


def check_drive_metadata(file: DriveFile, max_bytes: int) -> None:
    """Reject obviously unusable files using only Drive metadata (no download)."""
    if not is_mp4_name(file.name):
        raise InvalidVideoError(f"{file.name!r} is not an .mp4 file")
    if file.mime_type not in MP4_MIME_TYPES:
        raise InvalidVideoError(f"{file.name!r} has unexpected MIME type {file.mime_type!r}")
    if file.size is not None:
        if file.size <= 0:
            raise InvalidVideoError(f"{file.name!r} is empty (0 bytes)")
        if file.size > max_bytes:
            raise InvalidVideoError(f"{file.name!r} is {file.size / 1_048_576:.0f} MiB; limit is {max_bytes // 1_048_576} MiB")


def check_mp4_file(path: Path, max_bytes: int) -> None:
    """Verify a downloaded file is non-empty, within limits and starts like an MP4 (``ftyp`` box)."""
    size = path.stat().st_size
    if size <= 0:
        raise InvalidVideoError("downloaded file is empty")
    if size > max_bytes:
        raise InvalidVideoError(f"file is {size / 1_048_576:.0f} MiB; limit is {max_bytes // 1_048_576} MiB")
    with path.open("rb") as fh:
        header = fh.read(12)
    # ISO base media files begin with a box: 4-byte size, then the type 'ftyp'.
    if len(header) < 12 or header[4:8] != b"ftyp":
        raise InvalidVideoError("file does not look like an MP4 (missing 'ftyp' header)")
