"""Pure slot arithmetic for scheduling mode (no I/O, easy to test).

With ``posts_per_day = N`` and a posting window ``[start, end)`` in the
configured time zone, the day is split into ``N`` equal intervals and one post
goes out at the *start* of each interval::

    N=3, window 09:00-21:00  ->  09:00, 13:00, 17:00

Slots are computed from the *local* calendar day, so DST changes are handled by
``zoneinfo``. Everything returned is timezone-aware UTC.
"""

from __future__ import annotations

from dataclasses import dataclass
from datetime import UTC, date, datetime, time, timedelta
from zoneinfo import ZoneInfo


@dataclass(frozen=True, slots=True)
class ScheduleConfig:
    """Parameters that define the daily slot grid."""

    posts_per_day: int
    window_start: time
    window_end: time
    tz: ZoneInfo


def slots_for_day(cfg: ScheduleConfig, day: date) -> list[datetime]:
    """All publishing slots (UTC) for one *local* calendar day, ascending."""
    start = datetime.combine(day, cfg.window_start, tzinfo=cfg.tz).astimezone(UTC)
    end = datetime.combine(day, cfg.window_end, tzinfo=cfg.tz).astimezone(UTC)
    step = (end - start) / cfg.posts_per_day
    # Whole seconds only: timestamps are stored with 1s precision.
    return [(start + step * i).replace(microsecond=0) for i in range(cfg.posts_per_day)]


def next_slot_after(cfg: ScheduleConfig, after: datetime) -> datetime:
    """First slot strictly later than ``after`` (an aware datetime)."""
    if after.tzinfo is None:
        raise ValueError("'after' must be timezone-aware")
    local_day = after.astimezone(cfg.tz).date()
    for offset in range(0, 367):
        for slot in slots_for_day(cfg, local_day + timedelta(days=offset)):
            if slot > after:
                return slot
    raise RuntimeError("no schedule slot found within a year; check the posting window")  # pragma: no cover
