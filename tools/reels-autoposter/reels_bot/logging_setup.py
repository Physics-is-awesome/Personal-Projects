"""Structured logging: console + rotating JSON file, with secret redaction.

Log calls attach structured fields via ``extra={...}``::

    log.info("video published", extra={"video_id": 7, "media_id": "1789..."})

* The **file** handler always writes one JSON object per line.
* The **console** handler writes ``text`` (default) or ``json`` (``LOG_FORMAT``).
* Any configured secret (e.g. the Instagram token) is replaced by ``***`` in the
  final rendered line, including tracebacks.

NOTE: do not use ``filename`` / ``name`` / ``message`` etc. as ``extra`` keys; they
collide with built-in ``LogRecord`` attributes. Use e.g. ``file_name``.
"""

from __future__ import annotations

import json
import logging
import logging.handlers
from collections.abc import Iterable
from datetime import UTC, datetime
from typing import Any

from .config import Settings

# Attribute names present on every LogRecord; anything else came from ``extra``.
_RESERVED = set(logging.LogRecord("", 0, "", 0, "", (), None).__dict__) | {"message", "asctime", "taskName"}


def _extras(record: logging.LogRecord) -> dict[str, Any]:
    return {k: v for k, v in record.__dict__.items() if k not in _RESERVED and not k.startswith("_")}


class _RedactMixin:
    """Mixin that scrubs secrets from the fully rendered log line."""

    _secrets: list[str]

    def _redact(self, text: str) -> str:
        for secret in self._secrets:
            text = text.replace(secret, "***")
        return text


class TextFormatter(_RedactMixin, logging.Formatter):
    """``2026-11-16 21:39:00 INFO reels_bot.service: message key=value ...``"""

    def __init__(self, secrets: Iterable[str]) -> None:
        super().__init__("%(asctime)s %(levelname)-7s %(name)s: %(message)s", datefmt="%Y-%m-%d %H:%M:%S")
        self._secrets = [s for s in secrets if s]

    def format(self, record: logging.LogRecord) -> str:
        line = super().format(record)  # includes traceback if any
        extras = _extras(record)
        if extras:
            head, sep, tail = line.partition("\n")
            head += " " + " ".join(f"{k}={v!r}" if isinstance(v, str) else f"{k}={v}" for k, v in extras.items())
            line = head + sep + tail
        return self._redact(line)


class JsonFormatter(_RedactMixin, logging.Formatter):
    """One compact JSON object per line."""

    def __init__(self, secrets: Iterable[str]) -> None:
        super().__init__()
        self._secrets = [s for s in secrets if s]

    def format(self, record: logging.LogRecord) -> str:
        payload: dict[str, Any] = {
            "ts": datetime.fromtimestamp(record.created, UTC).strftime("%Y-%m-%dT%H:%M:%S.%f")[:-3] + "Z",
            "level": record.levelname,
            "logger": record.name,
            "message": record.getMessage(),
            **_extras(record),
        }
        if record.exc_info:
            payload["exception"] = self.formatException(record.exc_info)
        return self._redact(json.dumps(payload, default=str, ensure_ascii=False))


def setup_logging(settings: Settings) -> None:
    """Configure the ``reels_bot`` logger tree. Safe to call more than once."""
    logger = logging.getLogger("reels_bot")
    logger.setLevel(settings.log_level)
    logger.propagate = False
    for handler in list(logger.handlers):  # idempotent: drop handlers from a previous call
        logger.removeHandler(handler)
        handler.close()

    secrets = settings.secrets()

    console = logging.StreamHandler()
    console.setFormatter(JsonFormatter(secrets) if settings.log_format == "json" else TextFormatter(secrets))
    logger.addHandler(console)

    try:
        settings.log_dir.mkdir(parents=True, exist_ok=True)
        file_handler = logging.handlers.RotatingFileHandler(
            settings.log_dir / "reels_bot.log",
            maxBytes=settings.log_max_bytes,
            backupCount=settings.log_backup_count,
            encoding="utf-8",
        )
        file_handler.setFormatter(JsonFormatter(secrets))
        logger.addHandler(file_handler)
    except OSError as exc:  # read-only FS etc.: keep running with console only
        logger.warning("file logging disabled: %s", exc)

    # Third-party libraries are chatty at INFO; keep them quiet unless debugging.
    for noisy in ("googleapiclient", "urllib3", "google.auth", "httplib2"):
        logging.getLogger(noisy).setLevel(logging.WARNING)
