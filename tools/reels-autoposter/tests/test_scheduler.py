from __future__ import annotations

from datetime import UTC, date, datetime, time
from zoneinfo import ZoneInfo

import pytest

from reels_bot.scheduler import ScheduleConfig, next_slot_after, slots_for_day

UTC_CFG = ScheduleConfig(3, time(9, 0), time(21, 0), ZoneInfo("UTC"))


def test_slots_are_evenly_spaced() -> None:
    slots = slots_for_day(UTC_CFG, date(2026, 11, 16))
    assert [s.hour for s in slots] == [9, 13, 17]
    assert all(s.tzinfo is not None for s in slots)


def test_single_post_per_day_goes_at_window_start() -> None:
    cfg = ScheduleConfig(1, time(8, 30), time(20, 0), ZoneInfo("UTC"))
    assert slots_for_day(cfg, date(2026, 11, 16)) == [datetime(2026, 11, 16, 8, 30, tzinfo=UTC)]


def test_next_slot_is_strictly_after() -> None:
    at_slot = datetime(2026, 11, 16, 13, 0, tzinfo=UTC)
    assert next_slot_after(UTC_CFG, at_slot) == datetime(2026, 11, 16, 17, 0, tzinfo=UTC)


def test_next_slot_rolls_to_next_day() -> None:
    late = datetime(2026, 11, 16, 18, 0, tzinfo=UTC)
    assert next_slot_after(UTC_CFG, late) == datetime(2026, 11, 17, 9, 0, tzinfo=UTC)


def test_next_slot_before_window_uses_same_day() -> None:
    early = datetime(2026, 11, 16, 3, 0, tzinfo=UTC)
    assert next_slot_after(UTC_CFG, early) == datetime(2026, 11, 16, 9, 0, tzinfo=UTC)


def test_timezone_is_honoured() -> None:
    cfg = ScheduleConfig(2, time(9, 0), time(21, 0), ZoneInfo("America/New_York"))
    slots = slots_for_day(cfg, date(2026, 11, 16))  # EST = UTC-5
    assert slots[0] == datetime(2026, 11, 16, 14, 0, tzinfo=UTC)
    assert slots[1] == datetime(2026, 11, 16, 20, 0, tzinfo=UTC)


def test_dst_change_keeps_local_wall_clock() -> None:
    cfg = ScheduleConfig(1, time(9, 0), time(21, 0), ZoneInfo("America/New_York"))
    # US DST ended at 02:00 on 2026-11-01, so Oct 31 is EDT (UTC-4) and Nov 1 is EST (UTC-5).
    before = slots_for_day(cfg, date(2026, 10, 31))[0]
    after = slots_for_day(cfg, date(2026, 11, 1))[0]
    assert before.hour == 13
    assert after.hour == 14


def test_naive_datetime_rejected() -> None:
    with pytest.raises(ValueError):
        next_slot_after(UTC_CFG, datetime(2026, 11, 16, 9, 0))
