"""DriveClient tests against a fake ``googleapiclient`` service object."""

from __future__ import annotations

import json
import random
from collections.abc import Callable
from typing import Any

import httplib2
import pytest
from googleapiclient.errors import HttpError

from reels_bot.config import Settings
from reels_bot.drive import DriveClient, translate_http_error
from reels_bot.errors import (
    AuthError,
    NotFoundError,
    PermanentError,
    RateLimitError,
    TransientError,
)
from reels_bot.retry import RetryPolicy, Retryer


def http_error(status: int, reason: str = "", message: str = "msg", headers: dict[str, str] | None = None) -> HttpError:
    resp = httplib2.Response({"status": str(status), **(headers or {})})
    content = json.dumps({"error": {"message": message, "errors": [{"reason": reason}] if reason else []}}).encode()
    return HttpError(resp, content)


@pytest.mark.parametrize(
    ("status", "reason", "expected"),
    [
        (403, "rateLimitExceeded", RateLimitError),
        (403, "userRateLimitExceeded", RateLimitError),
        (403, "dailyLimitExceeded", RateLimitError),
        (429, "", RateLimitError),
        (401, "", AuthError),
        (404, "", NotFoundError),
        (500, "", TransientError),
        (503, "", TransientError),
        (403, "forbidden", PermanentError),
        (400, "", PermanentError),
    ],
)
def test_translate_http_error(status: int, reason: str, expected: type[Exception]) -> None:
    assert type(translate_http_error(http_error(status, reason), "op")) is expected


def test_translate_reads_retry_after() -> None:
    err = translate_http_error(http_error(429, headers={"retry-after": "17"}), "op")
    assert isinstance(err, RateLimitError) and err.retry_after == 17


class _Req:
    def __init__(self, result: Any) -> None:
        self.result = result

    def execute(self) -> Any:
        if isinstance(self.result, Exception):
            raise self.result
        return self.result


class FakeFiles:
    def __init__(self) -> None:
        self.parents = ["pending"]
        self.updates: list[dict[str, Any]] = []
        self.list_results: list[Any] = []

    def get(self, **kw: Any) -> _Req:
        if kw.get("fields") == "id,parents":
            return _Req({"id": kw["fileId"], "parents": list(self.parents)})
        return _Req({"id": kw["fileId"], "name": "root", "mimeType": "application/vnd.google-apps.folder"})

    def update(self, **kw: Any) -> _Req:
        self.updates.append(kw)
        return _Req({"id": kw["fileId"]})

    def list(self, **kw: Any) -> _Req:
        return _Req(self.list_results.pop(0))

    def create(self, **kw: Any) -> _Req:
        return _Req({"id": f"new-{kw['body']['name']}"})


class FakeService:
    def __init__(self) -> None:
        self.f = FakeFiles()

    def files(self) -> FakeFiles:
        return self.f


@pytest.fixture
def client(make_settings: Callable[..., Settings]) -> tuple[DriveClient, FakeService]:
    service = FakeService()
    retryer = Retryer(RetryPolicy(max_attempts=3, jitter=0), sleep=lambda _s: None, rng=random.Random(0))
    return DriveClient(make_settings(), retryer, service=service), service


def test_ensure_layout_creates_missing_folders_and_caches(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [{"files": [{"id": "P", "name": "pending"}]}, {"files": []}]  # uploaded/ missing
    layout = drive.ensure_layout()
    assert (layout.pending_id, layout.uploaded_id) == ("P", "new-uploaded")
    assert drive.ensure_layout() is layout  # cached: no more list() calls (list_results is empty)


def test_move_removes_pending_and_adds_uploaded(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [{"files": [{"id": "P"}]}, {"files": [{"id": "U"}]}]
    service.f.parents = ["P"]  # the file currently sits in the resolved pending/ folder
    drive.move_to_uploaded("file1")
    update = service.f.updates[0]
    assert update["addParents"] == "U" and update["removeParents"] == "P"


def test_move_is_idempotent_when_already_in_uploaded(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [{"files": [{"id": "P"}]}, {"files": [{"id": "U"}]}]
    service.f.parents = ["U"]
    drive.move_to_uploaded("file1")
    assert service.f.updates == []


def test_list_pending_pages_through_results(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    item = lambda n: {"id": n, "name": f"{n}.mp4", "mimeType": "video/mp4", "size": "10", "md5Checksum": n}  # noqa: E731
    service.f.list_results = [
        {"files": [{"id": "P"}]},
        {"files": [{"id": "U"}]},
        {"files": [item("a")], "nextPageToken": "t2"},
        {"files": [item("b")]},
    ]
    files = drive.list_pending_videos()
    assert [f.id for f in files] == ["a", "b"] and files[0].size == 10 and files[0].md5 == "a"


def test_transient_drive_error_is_retried(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    calls = {"n": 0}
    original = service.f.get

    def flaky(**kw: Any) -> _Req:
        calls["n"] += 1
        if calls["n"] == 1:
            return _Req(http_error(503))
        return original(**kw)

    service.f.get = flaky  # type: ignore[method-assign]
    service.f.list_results = [{"files": [{"id": "P"}]}, {"files": [{"id": "U"}]}]
    assert drive.ensure_layout().pending_id == "P" and calls["n"] == 2


def test_missing_root_folder_gives_actionable_error(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.get = lambda **kw: _Req(http_error(404))  # type: ignore[method-assign]
    with pytest.raises(NotFoundError, match="shared with the service account"):
        drive.ensure_layout()


def test_missing_credentials_file_is_an_auth_error(make_settings: Callable[..., Settings], tmp_path) -> None:  # type: ignore[no-untyped-def]
    retryer = Retryer(RetryPolicy())
    with pytest.raises(AuthError, match="service-account"):
        DriveClient(make_settings(google_service_account_file=tmp_path / "nope.json"), retryer)


# ------------------------------------------------- anti-repost Drive helpers
def test_list_uploaded_md5s_pages_and_skips_files_without_hash(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [
        {"files": [{"id": "P"}]},  # pending/ folder lookup
        {"files": [{"id": "U"}]},  # uploaded/ folder lookup
        {"files": [{"md5Checksum": "aaa"}, {}], "nextPageToken": "t2"},
        {"files": [{"md5Checksum": "bbb"}, {"md5Checksum": "aaa"}]},
    ]
    assert drive.list_uploaded_md5s() == {"aaa", "bbb"}


def test_list_uploaded_md5s_propagates_errors_so_the_caller_can_fail_closed(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [{"files": [{"id": "P"}]}, {"files": [{"id": "U"}]}, http_error(500), http_error(500), http_error(500)]
    with pytest.raises(TransientError):
        drive.list_uploaded_md5s()


def test_stamp_published_writes_app_properties_only(client) -> None:  # type: ignore[no-untyped-def]
    from datetime import UTC, datetime

    drive, service = client
    drive.stamp_published("file1", "1790001", datetime(2026, 11, 16, 12, 0, tzinfo=UTC))
    update = service.f.updates[0]
    assert update["fileId"] == "file1"
    assert update["body"] == {"appProperties": {"ig_media_id": "1790001", "ig_posted_at": "2026-11-16T12:00:00Z"}}
    assert "addParents" not in update and "removeParents" not in update  # does not move the file


def test_stamp_published_without_media_id_uses_placeholder(client) -> None:  # type: ignore[no-untyped-def]
    from datetime import UTC, datetime

    drive, service = client
    drive.stamp_published("file1", None, datetime(2026, 11, 16, 12, 0, tzinfo=UTC))
    assert service.f.updates[0]["body"]["appProperties"]["ig_media_id"] == "unknown"


def test_pending_listing_exposes_app_properties(client) -> None:  # type: ignore[no-untyped-def]
    drive, service = client
    service.f.list_results = [
        {"files": [{"id": "P"}]},
        {"files": [{"id": "U"}]},
        {"files": [{"id": "a", "name": "a.mp4", "mimeType": "video/mp4", "size": "5", "md5Checksum": "m", "appProperties": {"ig_media_id": "42"}}]},
    ]
    (file,) = drive.list_pending_videos()
    assert file.app_properties == {"ig_media_id": "42"}
