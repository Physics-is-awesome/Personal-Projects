from __future__ import annotations

import random
from collections.abc import Callable
from pathlib import Path
from typing import Any

import pytest
import requests

from reels_bot.config import Settings
from reels_bot.errors import (
    AuthError,
    ContainerExpiredError,
    InvalidVideoError,
    NotReadyError,
    PermanentError,
    RateLimitError,
    TransientError,
)
from reels_bot.instagram import InstagramClient, classify_error
from reels_bot.models import Container
from reels_bot.retry import RetryPolicy, Retryer


class FakeResponse:
    def __init__(self, status: int = 200, body: Any = None, headers: dict[str, str] | None = None) -> None:
        self.status_code = status
        self._body = body if body is not None else {}
        self.headers = headers or {}

    def json(self) -> Any:
        if self._body is ValueError:
            raise ValueError("no json")
        return self._body


class FakeSession:
    """Plays back a script of responses/exceptions and records every request."""

    def __init__(self, script: list[Any]) -> None:
        self.script = list(script)
        self.calls: list[dict[str, Any]] = []
        self.headers: dict[str, str] = {}

    def request(self, method: str, url: str, **kwargs: Any) -> FakeResponse:
        data = kwargs.get("data")
        if hasattr(data, "read"):  # a file handle: capture where it was positioned, then drain it
            kwargs["data_len"] = len(data.read())
        self.calls.append({"method": method, "url": url, **kwargs})
        item = self.script.pop(0)
        if isinstance(item, Exception):
            raise item
        return item


@pytest.fixture
def client_factory(make_settings: Callable[..., Settings]) -> Callable[..., tuple[InstagramClient, FakeSession, list[float]]]:
    def factory(script: list[Any], *, timeout: int = 900, clock: list[float] | None = None):  # type: ignore[no-untyped-def]
        session = FakeSession(script)
        sleeps: list[float] = []
        ticks = clock if clock is not None else [0.0]

        def fake_sleep(seconds: float) -> None:
            sleeps.append(seconds)
            ticks[0] += seconds

        retryer = Retryer(RetryPolicy(max_attempts=3, base_delay=0.0, jitter=0), sleep=lambda _s: None, rng=random.Random(0))
        client = InstagramClient(
            make_settings(container_timeout=timeout, container_poll_interval=10),
            retryer,
            session,  # type: ignore[arg-type]
            sleep=fake_sleep,
            monotonic=lambda: ticks[0],
        )
        return client, session, sleeps

    return factory


# ------------------------------------------------------------- classify_error
@pytest.mark.parametrize(
    ("status", "body", "expected"),
    [
        (400, {"error": {"code": 190, "message": "token expired"}}, AuthError),
        (401, {}, AuthError),
        (403, {"error": {"code": 200, "message": "permission"}}, AuthError),
        (400, {"error": {"code": 4, "message": "app limit"}}, RateLimitError),
        (400, {"error": {"code": 17, "message": "user limit"}}, RateLimitError),
        (400, {"error": {"code": 80002, "message": "BUC limit"}}, RateLimitError),
        (429, {}, RateLimitError),
        (400, {"error": {"code": 9007, "error_subcode": 2207027, "message": "not ready"}}, NotReadyError),
        (500, {}, TransientError),
        (400, {"error": {"code": 2, "message": "temporary"}}, TransientError),
        (400, {"error": {"code": 1, "is_transient": True, "message": "x"}}, TransientError),
        (400, {"error": {"code": 100, "message": "bad param"}}, PermanentError),
    ],
)
def test_classify_error(status: int, body: dict[str, Any], expected: type[Exception]) -> None:
    assert type(classify_error(status, body)) is expected


def test_classify_rupload_debug_info() -> None:
    retriable = classify_error(500, {"debug_info": {"retriable": True, "type": "X", "message": "m"}})
    fatal = classify_error(400, {"debug_info": {"retriable": False, "type": "X", "message": "m"}})
    assert type(retriable) is TransientError
    assert type(fatal) is PermanentError


def test_classify_reads_retry_after_header() -> None:
    err = classify_error(429, {}, {"Retry-After": "42"})
    assert isinstance(err, RateLimitError) and err.retry_after == 42


# ------------------------------------------------------------------ transport
def test_token_goes_in_header_not_url(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, _ = client_factory([FakeResponse(200, {"data": [{"quota_usage": 1, "config": {"quota_total": 50}}]})])
    quota = client.get_publishing_quota()
    assert quota is not None and (quota.used, quota.total) == (1, 50)
    call = session.calls[0]
    assert call["headers"]["Authorization"] == "OAuth SECRET-TOKEN"
    assert "SECRET-TOKEN" not in call["url"]
    assert "SECRET-TOKEN" not in str(call.get("params"))


def test_network_error_becomes_transient_and_is_retried(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, _ = client_factory(
        [requests.ConnectionError("down"), FakeResponse(200, {"data": [{"quota_usage": 0, "config": {"quota_total": 50}}]})]
    )
    assert client.get_publishing_quota() is not None
    assert len(session.calls) == 2


def test_create_container_sends_resumable_reels_params(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, _ = client_factory([FakeResponse(200, {"id": "C1", "uri": "https://rupload.facebook.com/x/C1"})])
    container = client.create_container("hello #tag")
    assert container == Container("C1", "https://rupload.facebook.com/x/C1")
    sent = session.calls[0]["data"]
    assert sent["media_type"] == "REELS" and sent["upload_type"] == "resumable" and sent["caption"] == "hello #tag"
    assert session.calls[0]["url"].endswith("/v26.0/1789/media")


def test_create_container_falls_back_to_default_upload_uri(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, _, _ = client_factory([FakeResponse(200, {"id": "C9"})])
    assert client.create_container("x").upload_uri == "https://rupload.facebook.com/ig-api-upload/v26.0/C9"


# -------------------------------------------------------------------- upload
def test_upload_sends_offset_and_file_size(client_factory, tmp_path: Path) -> None:  # type: ignore[no-untyped-def]
    video = tmp_path / "v.mp4"
    video.write_bytes(b"x" * 1000)
    client, session, _ = client_factory([FakeResponse(200, {"success": True})])
    client.upload_video(Container("C1", "https://rupload.example/C1"), video)
    call = session.calls[0]
    assert call["headers"]["offset"] == "0" and call["headers"]["file_size"] == "1000"
    assert call["data_len"] == 1000


def test_upload_resumes_from_reported_offset_after_network_failure(client_factory, tmp_path: Path) -> None:  # type: ignore[no-untyped-def]
    video = tmp_path / "v.mp4"
    video.write_bytes(b"y" * 1000)
    client, session, _ = client_factory(
        [
            requests.ConnectionError("dropped"),  # 1st upload attempt dies
            FakeResponse(200, {"status_code": "IN_PROGRESS", "video_status": {"uploading_phase": {"bytes_transferred": 400}}}),
            FakeResponse(200, {"success": True}),  # resumed upload
        ]
    )
    client.upload_video(Container("C1", "https://rupload.example/C1"), video)
    resumed = session.calls[2]
    assert resumed["headers"]["offset"] == "400"
    assert resumed["data_len"] == 600  # only the remaining bytes were sent


def test_upload_skips_when_instagram_already_has_everything(client_factory, tmp_path: Path) -> None:  # type: ignore[no-untyped-def]
    video = tmp_path / "v.mp4"
    video.write_bytes(b"z" * 100)
    client, session, _ = client_factory(
        [
            requests.ConnectionError("response lost"),
            FakeResponse(200, {"status_code": "IN_PROGRESS", "video_status": {"uploading_phase": {"bytes_transferred": 100}}}),
        ]
    )
    client.upload_video(Container("C1", "https://rupload.example/C1"), video)
    assert len(session.calls) == 2  # no third request


# ---------------------------------------------------------------- readiness
def test_wait_until_ready_polls_until_finished(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, sleeps = client_factory(
        [FakeResponse(200, {"status_code": "IN_PROGRESS"}), FakeResponse(200, {"status_code": "IN_PROGRESS"}), FakeResponse(200, {"status_code": "FINISHED"})]
    )
    client.wait_until_ready("C1")
    assert len(session.calls) == 3 and sleeps == [10, 10]


def test_wait_until_ready_error_is_invalid_video(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, _, _ = client_factory([FakeResponse(200, {"status_code": "ERROR", "status": "Bad codec"})])
    with pytest.raises(InvalidVideoError, match="Bad codec"):
        client.wait_until_ready("C1")


def test_wait_until_ready_expired(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, _, _ = client_factory([FakeResponse(200, {"status_code": "EXPIRED"})])
    with pytest.raises(ContainerExpiredError):
        client.wait_until_ready("C1")


def test_wait_until_ready_times_out(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, _, _ = client_factory([FakeResponse(200, {"status_code": "IN_PROGRESS"})] * 50, timeout=30)
    with pytest.raises(TransientError, match="timed out"):
        client.wait_until_ready("C1")


# ------------------------------------------------------------------ publish
def test_publish_returns_media_id(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, _ = client_factory([FakeResponse(200, {"id": "M1"})])
    assert client.publish_container("C1") == "M1"
    assert session.calls[0]["data"] == {"creation_id": "C1"}


def test_publish_is_never_blindly_retried_on_network_error(client_factory) -> None:  # type: ignore[no-untyped-def]
    """The request may have succeeded server-side; a retry could post the Reel twice."""
    client, session, _ = client_factory([requests.ConnectionError("lost response"), FakeResponse(200, {"id": "M-DUP"})])
    with pytest.raises(TransientError):
        client.publish_container("C1")
    assert len(session.calls) == 1


def test_publish_is_never_blindly_retried_on_5xx(client_factory) -> None:  # type: ignore[no-untyped-def]
    client, session, _ = client_factory([FakeResponse(500, {}), FakeResponse(200, {"id": "M-DUP"})])
    with pytest.raises(TransientError):
        client.publish_container("C1")
    assert len(session.calls) == 1


def test_publish_retries_only_the_explicit_not_ready_answer(client_factory) -> None:  # type: ignore[no-untyped-def]
    not_ready = FakeResponse(400, {"error": {"code": 9007, "error_subcode": 2207027, "message": "not ready"}})
    client, session, sleeps = client_factory([not_ready, not_ready, FakeResponse(200, {"id": "M1"})])
    assert client.publish_container("C1") == "M1"
    assert len(session.calls) == 3 and len(sleeps) == 2


def test_find_recent_reel_matches_caption_and_time(client_factory) -> None:  # type: ignore[no-untyped-def]
    from datetime import UTC, datetime

    body = {
        "data": [
            {"id": "old", "caption": "hello", "timestamp": "2026-01-01T00:00:00+0000"},
            {"id": "other", "caption": "different", "timestamp": "2026-11-16T12:05:00+0000"},
            {"id": "match", "caption": "hello", "timestamp": "2026-11-16T12:05:00+0000"},
        ]
    }
    client, _, _ = client_factory([FakeResponse(200, body)])
    assert client.find_recent_reel("hello", datetime(2026, 11, 16, 12, 0, tzinfo=UTC)) == "match"
