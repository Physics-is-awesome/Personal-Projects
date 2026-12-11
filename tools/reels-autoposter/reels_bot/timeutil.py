"""Small UTC time helpers. All timestamps in SQLite are UTC ISO-8601 strings."""

from __future__ import annotations

from datetime import UTC, datetime

_FMT = "%Y-%m-%dT%H:%M:%SZ"
EPOCH = datetime(1970, 1, 1, tzinfo=UTC)


def utc_now() -> datetime:
    """Current time as a timezone-aware UTC datetime."""
    return datetime.now(UTC)


def to_iso(dt: datetime) -> str:
    """Serialize an aware datetime as ``YYYY-MM-DDTHH:MM:SSZ`` (UTC, 1s precision).

    The fixed-width format means string comparison in SQL equals time comparison.
    """
    if dt.tzinfo is None:
        raise ValueError("naive datetimes are not allowed; use timezone-aware UTC")
    return dt.astimezone(UTC).strftime(_FMT)


def from_iso(value: str) -> datetime:
    """Inverse of :func:`to_iso`. An empty string maps to the epoch."""
    if not value:
        return EPOCH
    return datetime.strptime(value, _FMT).replace(tzinfo=UTC)
