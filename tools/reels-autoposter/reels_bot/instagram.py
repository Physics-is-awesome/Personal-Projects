"""Instagram Graph API client: publish Reels via the *resumable upload* flow.

Flow (see README for the prerequisites and links):

1. ``POST /{ig-user-id}/media``  (``media_type=REELS``, ``upload_type=resumable``)
   -> returns a container ``id`` and an upload ``uri`` on ``rupload.facebook.com``.
2. ``POST <uri>`` with the raw file bytes (headers ``offset`` and ``file_size``).
3. Poll ``GET /{container-id}?fields=status_code`` until ``FINISHED``.
4. ``POST /{ig-user-id}/media_publish`` (``creation_id=<container id>``) -> media id.

Resumable upload streams the file straight from this machine, so the video does
not need a public URL.
"""

from __future__ import annotations

import logging
import time
from collections.abc import Callable
from datetime import UTC, datetime, timedelta
from pathlib import Path
from typing import Any

import requests

from .config import Settings
from .errors import (
    AuthError,
    ContainerExpiredError,
    InvalidVideoError,
    NotReadyError,
    PermanentError,
    RateLimitError,
    ReelsBotError,
    TransientError,
)
from .models import Container, ContainerStatus, Quota
from .retry import Retryer

log = logging.getLogger(__name__)

# Meta Graph API error codes (https://developers.facebook.com/docs/graph-api/guides/error-handling)
_AUTH_CODES = {10, 102, 190, 200, 463, 467}  # bad/expired token, missing permission
_RATE_LIMIT_CODES = {4, 17, 32, 613} | set(range(80000, 80015))  # app / user / page / business-use-case limits
_TRANSIENT_CODES = {1, 2}  # "unknown error" / "service temporarily unavailable"
_NOT_READY_CODE = 9007  # "media is not ready for publishing"
_NOT_READY_SUBCODE = 2207027

_CONNECT_TIMEOUT = 15
_READ_TIMEOUT = 120
_UPLOAD_READ_TIMEOUT = 600


def _retry_after(headers: Any) -> float | None:
    value = headers.get("Retry-After") if headers else None
    try:
        return float(value) if value is not None else None
    except (TypeError, ValueError):
        return None


def classify_error(status: int, body: Any, headers: Any = None) -> ReelsBotError:
    """Translate an HTTP status + Graph/rupload error body into the right exception type."""
    body = body if isinstance(body, dict) else {}
    retry_after = _retry_after(headers)

    # rupload.facebook.com style: {"debug_info": {"retriable": bool, "type": str, "message": str}}
    debug = body.get("debug_info")
    if isinstance(debug, dict) and "error" not in body:
        text = f"Instagram upload error (HTTP {status}): {debug.get('type', '')} {debug.get('message', '')}".strip()
        return TransientError(text, retry_after=retry_after) if debug.get("retriable") else PermanentError(text)

    err = body.get("error") if isinstance(body.get("error"), dict) else {}
    code = err.get("code")
    subcode = err.get("error_subcode")
    message = err.get("message") or f"HTTP {status}"
    text = f"Instagram API error (HTTP {status}, code={code}, subcode={subcode}): {message}"

    if status == 401 or code in _AUTH_CODES:
        return AuthError(text)
    if status == 429 or code in _RATE_LIMIT_CODES:
        return RateLimitError(text, retry_after=retry_after)
    if code == _NOT_READY_CODE or subcode == _NOT_READY_SUBCODE:
        return NotReadyError(text, retry_after=retry_after)
    if err.get("is_transient") or code in _TRANSIENT_CODES or status >= 500:
        return TransientError(text, retry_after=retry_after)
    return PermanentError(text)


def _as_int(value: Any) -> int | None:
    try:
        return int(value)
    except (TypeError, ValueError):
        return None


class InstagramClient:
    """Minimal, well-behaved wrapper around the parts of the Graph API we use."""

    def __init__(
        self,
        settings: Settings,
        retryer: Retryer,
        session: requests.Session | None = None,
        *,
        sleep: Callable[[float], None] = time.sleep,
        monotonic: Callable[[], float] = time.monotonic,
    ) -> None:
        self._account_id = settings.instagram_account_id
        self._token = settings.instagram_access_token
        version = settings.graph_api_version
        self._api = f"{settings.graph_base_url.rstrip('/')}/{version}"
        self._rupload = f"{settings.rupload_base_url.rstrip('/')}/ig-api-upload/{version}"
        self._poll_interval = settings.container_poll_interval
        self._timeout = settings.container_timeout
        self._retry = retryer
        self._sleep = sleep
        self._monotonic = monotonic
        self._session = session or requests.Session()
        self._session.headers.update({"User-Agent": "reels-autoposter/1.0"})

    # ---------------------------------------------------------------- transport
    def _request(
        self,
        method: str,
        url: str,
        *,
        params: dict[str, Any] | None = None,
        data: Any = None,
        headers: dict[str, str] | None = None,
        timeout: tuple[float, float] = (_CONNECT_TIMEOUT, _READ_TIMEOUT),
    ) -> dict[str, Any]:
        """One HTTP call. Raises a classified exception for transport and API errors.

        The token travels in the ``Authorization`` header (never in the URL), so it
        cannot leak through request logging or exception messages.
        """
        merged = {"Authorization": f"OAuth {self._token}", **(headers or {})}
        try:
            response = self._session.request(method, url, params=params, data=data, headers=merged, timeout=timeout)
        except (requests.ConnectionError, requests.Timeout, requests.exceptions.ChunkedEncodingError) as exc:
            raise TransientError(f"network error calling Instagram: {type(exc).__name__}") from exc
        except requests.RequestException as exc:
            raise PermanentError(f"invalid request to Instagram: {type(exc).__name__}: {exc}") from exc

        try:
            body: Any = response.json()
        except ValueError:
            body = {}
        if response.status_code >= 400 or (isinstance(body, dict) and "error" in body):
            raise classify_error(response.status_code, body, response.headers)
        return body if isinstance(body, dict) else {}

    # ------------------------------------------------------------------- quota
    def get_publishing_quota(self) -> Quota | None:
        """Current usage of the rolling 24h publishing quota (``None`` if unavailable)."""
        body = self._retry.call(
            lambda: self._request(
                "GET",
                f"{self._api}/{self._account_id}/content_publishing_limit",
                params={"fields": "quota_usage,config"},
            ),
            op="ig.quota",
        )
        rows = body.get("data") or []
        if not rows:
            return None
        row = rows[0]
        used = _as_int(row.get("quota_usage"))
        total = _as_int((row.get("config") or {}).get("quota_total"))
        if used is None or total is None:
            return None
        return Quota(used=used, total=total)

    # --------------------------------------------------------------- publishing
    def create_container(self, caption: str) -> Container:
        """Step 1: create a Reels container prepared for a resumable upload."""
        body = self._retry.call(
            lambda: self._request(
                "POST",
                f"{self._api}/{self._account_id}/media",
                data={"media_type": "REELS", "upload_type": "resumable", "caption": caption},
            ),
            op="ig.create_container",
        )
        container_id = body.get("id")
        if not container_id:
            raise PermanentError("Instagram did not return a container id")
        uri = body.get("uri") or f"{self._rupload}/{container_id}"
        return Container(id=str(container_id), upload_uri=str(uri))

    def upload_video(self, container: Container, path: Path) -> None:
        """Step 2: stream the file to rupload.facebook.com, resuming after network failures."""
        size = path.stat().st_size
        first_try = True

        def attempt() -> None:
            nonlocal first_try
            offset = 0
            if not first_try:
                # A previous attempt may have delivered part of the file: ask Instagram how much.
                offset = self._bytes_received(container.id)
                if offset >= size:
                    return
            first_try = False
            with path.open("rb") as fh:
                fh.seek(offset)
                body = self._request(
                    "POST",
                    container.upload_uri,
                    data=fh,  # streamed; Content-Length = bytes remaining
                    headers={
                        "offset": str(offset),
                        "file_size": str(size),
                        "Content-Type": "application/octet-stream",
                    },
                    timeout=(_CONNECT_TIMEOUT, _UPLOAD_READ_TIMEOUT),
                )
            if body.get("success") is not True:
                raise TransientError(f"unexpected upload response: {body!r}")

        log.info("uploading video", extra={"container_id": container.id, "size_bytes": size})
        self._retry.call(attempt, op="ig.upload")

    def _bytes_received(self, container_id: str) -> int:
        """Bytes Instagram already has for this container (0 if it cannot tell us)."""
        try:
            status = self.get_container_status(container_id)
        except ReelsBotError:
            return 0
        return status.bytes_transferred or 0

    def get_container_status(self, container_id: str) -> ContainerStatus:
        """Step 3 helper: ``status_code`` plus upload progress."""
        body = self._retry.call(
            lambda: self._request(
                "GET",
                f"{self._api}/{container_id}",
                params={"fields": "id,status,status_code,video_status"},
            ),
            op="ig.container_status",
        )
        uploading = (body.get("video_status") or {}).get("uploading_phase") or {}
        return ContainerStatus(
            status_code=str(body.get("status_code") or "").upper(),
            status_message=body.get("status"),
            bytes_transferred=_as_int(uploading.get("bytes_transferred")),
        )

    def wait_until_ready(self, container_id: str) -> None:
        """Poll until Instagram has finished processing the video."""
        deadline = self._monotonic() + self._timeout
        while True:
            status = self.get_container_status(container_id)
            code = status.status_code
            if code in ("FINISHED", "PUBLISHED"):
                return
            if code == "ERROR":
                raise InvalidVideoError(f"Instagram rejected the video: {status.status_message or 'no details given'}")
            if code == "EXPIRED":
                raise ContainerExpiredError("Instagram container expired before publishing")
            if self._monotonic() >= deadline:
                raise TransientError(f"timed out after {self._timeout}s waiting for Instagram to process the video")
            self._sleep(self._poll_interval)

    def publish_container(self, container_id: str) -> str:
        """Step 4: publish a ready container and return the new media id.

        Deliberately **not** retried inline on network/5xx errors: the request may
        have reached Instagram and published the Reel even though we never saw the
        response. Blindly retrying could double-post. Instead the error propagates,
        and the next attempt first checks the container's status (``PUBLISHED``?)
        before deciding what to do. Only the explicit "not ready yet" answer is
        retried here, because it guarantees nothing was published.
        """
        url = f"{self._api}/{self._account_id}/media_publish"
        for attempt in range(1, 7):
            try:
                body = self._request("POST", url, data={"creation_id": container_id})
                break
            except NotReadyError:
                if attempt == 6:
                    raise
                log.info("container not ready to publish yet", extra={"container_id": container_id, "attempt": attempt})
                self._sleep(5 * attempt)
        media_id = body.get("id")
        if not media_id:
            raise PermanentError("Instagram did not return a media id after publishing")
        return str(media_id)

    def find_recent_reel(self, caption: str, since: datetime) -> str | None:
        """Best-effort lookup of a recently published Reel by caption (crash recovery only)."""
        body = self._retry.call(
            lambda: self._request(
                "GET",
                f"{self._api}/{self._account_id}/media",
                params={"fields": "id,caption,timestamp,media_product_type", "limit": 25},
            ),
            op="ig.recent_media",
        )
        wanted = caption.strip()
        cutoff = since - timedelta(minutes=10)
        for item in body.get("data", []):
            if (item.get("caption") or "").strip() != wanted:
                continue
            try:
                stamp = datetime.strptime(item["timestamp"], "%Y-%m-%dT%H:%M:%S%z").astimezone(UTC)
            except (KeyError, ValueError):
                continue
            if stamp >= cutoff:
                return str(item["id"])
        return None
