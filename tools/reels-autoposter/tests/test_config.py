from __future__ import annotations

from datetime import time
from pathlib import Path

import pytest

from reels_bot.config import Settings, parse_clock, parse_duration
from reels_bot.errors import ConfigError

REQUIRED = {
    "GOOGLE_DRIVE_FOLDER_ID": "folder",
    "INSTAGRAM_ACCOUNT_ID": "1789",
    "INSTAGRAM_ACCESS_TOKEN": "tok",
}


@pytest.mark.parametrize(
    ("raw", "expected"),
    [("900", 900), ("900s", 900), ("15m", 900), ("1h", 3600), (" 2 M ", 120), ("1.5m", 90)],
)
def test_parse_duration(raw: str, expected: int) -> None:
    assert parse_duration(raw) == expected


@pytest.mark.parametrize("raw", ["", "abc", "0", "-5", "10x"])
def test_parse_duration_rejects_garbage(raw: str) -> None:
    with pytest.raises(ConfigError):
        parse_duration(raw)


def test_parse_clock() -> None:
    assert parse_clock("09:30") == time(9, 30)
    with pytest.raises(ConfigError):
        parse_clock("25:00")
    with pytest.raises(ConfigError):
        parse_clock("nine")


def test_defaults() -> None:
    s = Settings.from_env(dict(REQUIRED))
    assert s.polling_interval == 900
    assert s.database_path == Path("data/reels.db")
    assert not s.scheduling_enabled
    assert s.schedule is None


def test_polling_interval_and_database_path_from_env() -> None:
    s = Settings.from_env({**REQUIRED, "POLLING_INTERVAL": "5m", "DATABASE_PATH": "/x/y.db"})
    assert s.polling_interval == 300
    assert s.database_path == Path("/x/y.db")


def test_missing_required_lists_all() -> None:
    with pytest.raises(ConfigError) as info:
        Settings.from_env({"GOOGLE_DRIVE_FOLDER_ID": "x"})
    assert "INSTAGRAM_ACCOUNT_ID" in str(info.value)
    assert "INSTAGRAM_ACCESS_TOKEN" in str(info.value)


def test_blank_required_value_is_missing() -> None:
    with pytest.raises(ConfigError):
        Settings.from_env({**REQUIRED, "INSTAGRAM_ACCESS_TOKEN": "   "})


def test_scheduling_enabled() -> None:
    s = Settings.from_env({**REQUIRED, "POSTS_PER_DAY": "3", "TIMEZONE": "America/New_York"})
    assert s.scheduling_enabled
    assert s.schedule is not None and s.schedule.posts_per_day == 3


@pytest.mark.parametrize(
    "extra",
    [
        {"POSTS_PER_DAY": "-1"},
        {"POSTS_PER_DAY": "999"},
        {"POSTS_PER_DAY": "x"},
        {"POSTS_PER_DAY": "2", "POSTING_WINDOW_START": "21:00", "POSTING_WINDOW_END": "09:00"},
        {"TIMEZONE": "Mars/Olympus"},
        {"LOG_LEVEL": "LOUD"},
        {"LOG_FORMAT": "xml"},
        {"REQUIRE_CAPTION": "maybe"},
    ],
)
def test_invalid_values_rejected(extra: dict[str, str]) -> None:
    with pytest.raises(ConfigError):
        Settings.from_env({**REQUIRED, **extra})


def test_token_not_in_repr() -> None:
    s = Settings.from_env({**REQUIRED, "INSTAGRAM_ACCESS_TOKEN": "super-secret-value"})
    assert "super-secret-value" not in repr(s)


def test_caption_footer_defaults_to_youtube_line() -> None:
    s = Settings.from_env(dict(REQUIRED))
    assert s.caption_footer == "See full video at YouTube channel in bio"


def test_caption_footer_can_be_customised_or_disabled() -> None:
    assert Settings.from_env({**REQUIRED, "CAPTION_FOOTER": "  Link in bio  "}).caption_footer == "Link in bio"
    # An explicitly empty value switches the footer off (it must NOT fall back to the default).
    assert Settings.from_env({**REQUIRED, "CAPTION_FOOTER": ""}).caption_footer == ""
