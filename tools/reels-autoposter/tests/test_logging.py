from __future__ import annotations

import json
import logging
from collections.abc import Callable

import pytest

from reels_bot.config import Settings
from reels_bot.logging_setup import setup_logging


@pytest.fixture(autouse=True)
def _reset_logger() -> None:
    yield
    logger = logging.getLogger("reels_bot")
    for handler in list(logger.handlers):
        logger.removeHandler(handler)
        handler.close()


def test_file_log_is_json_with_structured_fields_and_redaction(make_settings: Callable[..., Settings]) -> None:
    settings = make_settings()
    setup_logging(settings)
    log = logging.getLogger("reels_bot.test")
    log.info("video published", extra={"video_id": 7, "media_id": "1789", "error": "bad token SECRET-TOKEN"})
    try:
        raise RuntimeError("trace with SECRET-TOKEN inside")
    except RuntimeError:
        log.exception("boom")
    for handler in logging.getLogger("reels_bot").handlers:
        handler.flush()

    raw = (settings.log_dir / "reels_bot.log").read_text(encoding="utf-8")
    assert "SECRET-TOKEN" not in raw
    first = json.loads(raw.splitlines()[0])
    assert first["message"] == "video published" and first["video_id"] == 7 and first["level"] == "INFO"
    assert "***" in first["error"]
    assert "exception" in json.loads(raw.splitlines()[1])


def test_console_text_format_includes_extras_and_redacts(make_settings: Callable[..., Settings], capsys: pytest.CaptureFixture[str]) -> None:
    setup_logging(make_settings())
    logging.getLogger("reels_bot.test").warning("hello", extra={"token": "SECRET-TOKEN", "n": 3})
    err = capsys.readouterr().err
    assert "hello" in err and "n=3" in err and "SECRET-TOKEN" not in err


def test_rotation_is_configured(make_settings: Callable[..., Settings]) -> None:
    from logging.handlers import RotatingFileHandler

    setup_logging(make_settings(log_max_bytes=2048, log_backup_count=3))
    handlers = [h for h in logging.getLogger("reels_bot").handlers if isinstance(h, RotatingFileHandler)]
    assert len(handlers) == 1 and handlers[0].maxBytes == 2048 and handlers[0].backupCount == 3


def test_setup_is_idempotent(make_settings: Callable[..., Settings]) -> None:
    settings = make_settings()
    setup_logging(settings)
    setup_logging(settings)
    assert len(logging.getLogger("reels_bot").handlers) == 2  # console + file, not 4
