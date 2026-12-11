"""Configuration loaded from environment variables / a ``.env`` file."""

from __future__ import annotations

import os
import re
from collections.abc import Mapping
from dataclasses import dataclass, field
from datetime import time
from pathlib import Path
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

from dotenv import find_dotenv, load_dotenv

from .errors import ConfigError
from .scheduler import ScheduleConfig

_DURATION_RE = re.compile(r"^\s*(\d+(?:\.\d+)?)\s*([smh]?)\s*$", re.IGNORECASE)
_UNIT_SECONDS = {"": 1, "s": 1, "m": 60, "h": 3600}
_TRUE = {"1", "true", "yes", "on", "y"}
_FALSE = {"0", "false", "no", "off", "n"}

# Instagram's documented per-account publishing quota is on the order of 50-100
# API posts per rolling 24h; refuse nonsense schedules early.
MAX_POSTS_PER_DAY = 50

DEFAULT_CAPTION_FOOTER = "See full video at YouTube channel in bio"


def parse_duration(value: str, *, name: str = "duration") -> int:
    """Parse ``900``, ``900s``, ``15m`` or ``1h`` into whole seconds (bare numbers = seconds)."""
    match = _DURATION_RE.match(value)
    if not match:
        raise ConfigError(f"{name}: cannot parse {value!r} (use e.g. 900, 900s, 15m, 1h)")
    seconds = int(float(match.group(1)) * _UNIT_SECONDS[match.group(2).lower()])
    if seconds <= 0:
        raise ConfigError(f"{name}: must be greater than zero")
    return seconds


def parse_clock(value: str, *, name: str = "time") -> time:
    """Parse ``HH:MM`` into a :class:`datetime.time`."""
    try:
        hour_s, minute_s = value.strip().split(":")
        return time(int(hour_s), int(minute_s))
    except (ValueError, TypeError) as exc:
        raise ConfigError(f"{name}: expected HH:MM (24h), got {value!r}") from exc


def _parse_bool(value: str, *, name: str) -> bool:
    lowered = value.strip().lower()
    if lowered in _TRUE:
        return True
    if lowered in _FALSE:
        return False
    raise ConfigError(f"{name}: expected true/false, got {value!r}")


def _get_int(env: Mapping[str, str], name: str, default: int, *, minimum: int = 0, maximum: int | None = None) -> int:
    raw = env.get(name, "").strip()
    if not raw:
        return default
    try:
        value = int(raw)
    except ValueError as exc:
        raise ConfigError(f"{name}: expected an integer, got {raw!r}") from exc
    if value < minimum or (maximum is not None and value > maximum):
        upper = f" and <= {maximum}" if maximum is not None else ""
        raise ConfigError(f"{name}: must be >= {minimum}{upper}, got {value}")
    return value


def _get_str(env: Mapping[str, str], name: str, default: str) -> str:
    raw = env.get(name, "").strip()
    return raw or default


@dataclass(frozen=True, slots=True)
class Settings:
    """Validated, immutable application settings."""

    # --- required -----------------------------------------------------------
    google_drive_folder_id: str
    instagram_account_id: str
    instagram_access_token: str = field(repr=False)

    # --- core behaviour -----------------------------------------------------
    polling_interval: int = 900  # seconds
    database_path: Path = Path("data/reels.db")
    google_service_account_file: Path = Path("credentials/service-account.json")

    # --- Drive layout -------------------------------------------------------
    pending_folder_name: str = "pending"
    uploaded_folder_name: str = "uploaded"
    captions_filename: str = "captions.csv"
    # Line added to EVERY post, between the caption and the hashtags. "" disables it.
    caption_footer: str = DEFAULT_CAPTION_FOOTER

    # --- Instagram ----------------------------------------------------------
    graph_api_version: str = "v26.0"
    graph_base_url: str = "https://graph.facebook.com"
    rupload_base_url: str = "https://rupload.facebook.com"
    container_poll_interval: int = 15  # seconds between container status polls
    container_timeout: int = 900  # seconds to wait for Instagram to process a video

    # --- scheduling mode ----------------------------------------------------
    posts_per_day: int = 0  # 0 = publish as soon as a video is found
    posting_window_start: time = time(9, 0)
    posting_window_end: time = time(21, 0)
    timezone: ZoneInfo = ZoneInfo("UTC")

    # --- reliability --------------------------------------------------------
    max_attempts: int = 5  # per video, across cycles
    retry_base_delay: int = 300  # seconds; doubles per failed attempt
    retry_max_delay: int = 21600  # 6h cap
    http_retries: int = 4  # inline retries for a single API call
    require_caption: bool = True  # skip videos without a captions.csv row
    max_video_bytes: int = 1024 * 1024 * 1024  # 1 GiB sanity limit
    work_dir: Path = Path("data/work")

    # --- logging ------------------------------------------------------------
    log_level: str = "INFO"
    log_dir: Path = Path("logs")
    log_format: str = "text"  # console format: text | json (file is always JSON)
    log_max_bytes: int = 5 * 1024 * 1024
    log_backup_count: int = 5

    # ------------------------------------------------------------------ derived
    @property
    def scheduling_enabled(self) -> bool:
        return self.posts_per_day > 0

    @property
    def schedule(self) -> ScheduleConfig | None:
        if not self.scheduling_enabled:
            return None
        return ScheduleConfig(
            posts_per_day=self.posts_per_day,
            window_start=self.posting_window_start,
            window_end=self.posting_window_end,
            tz=self.timezone,
        )

    def secrets(self) -> list[str]:
        """Values that must never appear in logs."""
        return [self.instagram_access_token]

    # ---------------------------------------------------------------- factories
    @classmethod
    def from_env(cls, env: Mapping[str, str] | None = None, *, env_file: str | None = None) -> Settings:
        """Build settings from ``env`` (default: ``os.environ`` after loading ``.env``).

        Raises :class:`ConfigError` with *all* problems listed, not just the first.
        """
        if env is None:
            # usecwd=True: look for .env next to where the user launched the app.
            load_dotenv(env_file or find_dotenv(usecwd=True), override=False)
            env = os.environ

        required = ("GOOGLE_DRIVE_FOLDER_ID", "INSTAGRAM_ACCOUNT_ID", "INSTAGRAM_ACCESS_TOKEN")
        missing = [name for name in required if not env.get(name, "").strip()]
        if missing:
            raise ConfigError("missing required environment variables: " + ", ".join(missing))

        try:
            tz = ZoneInfo(_get_str(env, "TIMEZONE", "UTC"))
        except ZoneInfoNotFoundError as exc:
            raise ConfigError(f"TIMEZONE: unknown IANA time zone {env.get('TIMEZONE')!r}") from exc

        start = parse_clock(_get_str(env, "POSTING_WINDOW_START", "09:00"), name="POSTING_WINDOW_START")
        end = parse_clock(_get_str(env, "POSTING_WINDOW_END", "21:00"), name="POSTING_WINDOW_END")
        posts_per_day = _get_int(env, "POSTS_PER_DAY", 0, minimum=0, maximum=MAX_POSTS_PER_DAY)
        if posts_per_day > 0:
            if end <= start:
                raise ConfigError("POSTING_WINDOW_END must be later than POSTING_WINDOW_START")
            window_minutes = (end.hour * 60 + end.minute) - (start.hour * 60 + start.minute)
            if window_minutes / posts_per_day < 1:
                raise ConfigError("POSTS_PER_DAY is too high for the posting window (need >= 1 minute spacing)")

        polling = parse_duration(_get_str(env, "POLLING_INTERVAL", "900"), name="POLLING_INTERVAL")
        log_level = _get_str(env, "LOG_LEVEL", "INFO").upper()
        if log_level not in {"DEBUG", "INFO", "WARNING", "ERROR", "CRITICAL"}:
            raise ConfigError(f"LOG_LEVEL: invalid level {log_level!r}")
        log_format = _get_str(env, "LOG_FORMAT", "text").lower()
        if log_format not in {"text", "json"}:
            raise ConfigError("LOG_FORMAT: expected 'text' or 'json'")

        return cls(
            google_drive_folder_id=env["GOOGLE_DRIVE_FOLDER_ID"].strip(),
            instagram_account_id=env["INSTAGRAM_ACCOUNT_ID"].strip(),
            instagram_access_token=env["INSTAGRAM_ACCESS_TOKEN"].strip(),
            polling_interval=polling,
            database_path=Path(_get_str(env, "DATABASE_PATH", "data/reels.db")),
            google_service_account_file=Path(
                _get_str(env, "GOOGLE_SERVICE_ACCOUNT_FILE", "credentials/service-account.json")
            ),
            pending_folder_name=_get_str(env, "DRIVE_PENDING_FOLDER", "pending"),
            uploaded_folder_name=_get_str(env, "DRIVE_UPLOADED_FOLDER", "uploaded"),
            captions_filename=_get_str(env, "CAPTIONS_FILENAME", "captions.csv"),
            # Unlike other options, an explicitly EMPTY value is meaningful here: it turns the footer off.
            caption_footer=(env["CAPTION_FOOTER"].strip() if "CAPTION_FOOTER" in env else DEFAULT_CAPTION_FOOTER),
            graph_api_version=_get_str(env, "INSTAGRAM_GRAPH_API_VERSION", "v26.0"),
            graph_base_url=_get_str(env, "INSTAGRAM_GRAPH_BASE_URL", "https://graph.facebook.com"),
            rupload_base_url=_get_str(env, "INSTAGRAM_RUPLOAD_BASE_URL", "https://rupload.facebook.com"),
            container_poll_interval=_get_int(env, "CONTAINER_POLL_INTERVAL", 15, minimum=1),
            container_timeout=_get_int(env, "CONTAINER_TIMEOUT", 900, minimum=30),
            posts_per_day=posts_per_day,
            posting_window_start=start,
            posting_window_end=end,
            timezone=tz,
            max_attempts=_get_int(env, "MAX_ATTEMPTS", 5, minimum=1),
            retry_base_delay=_get_int(env, "RETRY_BASE_DELAY", 300, minimum=1),
            retry_max_delay=_get_int(env, "RETRY_MAX_DELAY", 21600, minimum=1),
            http_retries=_get_int(env, "HTTP_RETRIES", 4, minimum=1),
            require_caption=_parse_bool(_get_str(env, "REQUIRE_CAPTION", "true"), name="REQUIRE_CAPTION"),
            max_video_bytes=_get_int(env, "MAX_VIDEO_MB", 1024, minimum=1) * 1024 * 1024,
            work_dir=Path(_get_str(env, "WORK_DIR", "data/work")),
            log_level=log_level,
            log_dir=Path(_get_str(env, "LOG_DIR", "logs")),
            log_format=log_format,
            log_max_bytes=_get_int(env, "LOG_MAX_BYTES", 5 * 1024 * 1024, minimum=1024),
            log_backup_count=_get_int(env, "LOG_BACKUP_COUNT", 5, minimum=1),
        )
