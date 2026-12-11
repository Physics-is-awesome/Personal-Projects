"""Google Drive client (Drive API v3) authenticated with a service account.

Expected Drive layout (inside ``GOOGLE_DRIVE_FOLDER_ID``)::

    <root folder>/
        captions.csv
        pending/    <- drop .mp4 files here
        uploaded/   <- the bot moves files here after a successful upload

The ``pending`` and ``uploaded`` sub-folders are created automatically if missing.
"""

from __future__ import annotations

import hashlib
import json
import logging
import socket
import ssl
from collections.abc import Callable
from datetime import datetime
from pathlib import Path
from typing import Any, TypeVar

import httplib2
from google.oauth2 import service_account
from googleapiclient.discovery import build
from googleapiclient.errors import HttpError
from googleapiclient.http import MediaIoBaseDownload

from .config import Settings
from .errors import AuthError, NotFoundError, PermanentError, RateLimitError, TransientError
from .models import STAMP_MEDIA_ID_KEY, STAMP_POSTED_AT_KEY, DriveFile, DriveLayout
from .retry import Retryer
from .timeutil import to_iso

log = logging.getLogger(__name__)
T = TypeVar("T")

SCOPES = ["https://www.googleapis.com/auth/drive"]
FOLDER_MIME = "application/vnd.google-apps.folder"
SHEET_MIME = "application/vnd.google-apps.spreadsheet"
_FILE_FIELDS = "id,name,mimeType,size,md5Checksum,createdTime,modifiedTime,appProperties"
_DOWNLOAD_CHUNK = 8 * 1024 * 1024

# Drive reports quota/rate problems as HTTP 403 with one of these reasons.
_RATE_LIMIT_REASONS = {
    "rateLimitExceeded",
    "userRateLimitExceeded",
    "quotaExceeded",
    "dailyLimitExceeded",
    "sharingRateLimitExceeded",
}
_NETWORK_ERRORS = (ConnectionError, TimeoutError, ssl.SSLError, socket.timeout, socket.gaierror, httplib2.HttpLib2Error)


def _escape(value: str) -> str:
    """Escape a string for use inside a single-quoted Drive query literal."""
    return value.replace("\\", "\\\\").replace("'", "\\'")


def _file_from_api(item: dict[str, Any]) -> DriveFile:
    size = item.get("size")
    return DriveFile(
        id=item["id"],
        name=item["name"],
        mime_type=item.get("mimeType", ""),
        size=int(size) if size is not None else None,
        md5=item.get("md5Checksum"),
        created_time=item.get("createdTime"),
        modified_time=item.get("modifiedTime"),
        app_properties=dict(item.get("appProperties") or {}),
    )


def translate_http_error(exc: HttpError, op: str) -> Exception:
    """Map a Drive ``HttpError`` onto our exception hierarchy."""
    status = int(getattr(exc.resp, "status", 0) or 0)
    reasons: set[str] = set()
    message = str(exc)
    try:
        payload = json.loads(exc.content.decode("utf-8"))
        error = payload.get("error", {})
        message = error.get("message", message)
        reasons.update(e.get("reason", "") for e in error.get("errors", []))
        reasons.update(d.get("reason", "") for d in error.get("details", []) if isinstance(d, dict))
    except (ValueError, AttributeError, UnicodeDecodeError):
        pass

    retry_after: float | None = None
    header = exc.resp.get("retry-after") if hasattr(exc.resp, "get") else None
    if header:
        try:
            retry_after = float(header)
        except ValueError:
            retry_after = None

    text = f"Drive {op} failed (HTTP {status}): {message}"
    if status == 429 or (status == 403 and reasons & _RATE_LIMIT_REASONS):
        return RateLimitError(text, retry_after=retry_after)
    if status == 401:
        return AuthError(text)
    if status == 404:
        return NotFoundError(text)
    if status in (408, 500, 502, 503, 504):
        return TransientError(text, retry_after=retry_after)
    return PermanentError(text)


class DriveClient:
    """Everything the service needs from Google Drive."""

    def __init__(self, settings: Settings, retryer: Retryer, service: Any | None = None) -> None:
        self._settings = settings
        self._retry = retryer
        self._service = service or self._build_service(settings.google_service_account_file)
        self._layout: DriveLayout | None = None

    # ------------------------------------------------------------------ set-up
    @staticmethod
    def _build_service(credentials_file: Path) -> Any:
        if not credentials_file.is_file():
            raise AuthError(
                f"Google service-account key not found at {credentials_file}. "
                "See README > 'Google Drive API setup'."
            )
        creds = service_account.Credentials.from_service_account_file(str(credentials_file), scopes=SCOPES)
        # cache_discovery=False avoids a noisy warning and a pointless disk cache.
        return build("drive", "v3", credentials=creds, cache_discovery=False)

    def _execute(self, make_request: Callable[[], Any], op: str) -> Any:
        """Run a Drive request with retry/backoff and error translation."""

        def attempt() -> Any:
            try:
                return make_request().execute()
            except HttpError as exc:
                raise translate_http_error(exc, op) from exc
            except _NETWORK_ERRORS as exc:
                raise TransientError(f"Drive {op}: network error: {exc}") from exc

        return self._retry.call(attempt, op=f"drive.{op}")

    def _find_folder(self, name: str, parent_id: str) -> str | None:
        query = (
            f"name = '{_escape(name)}' and '{parent_id}' in parents "
            f"and mimeType = '{FOLDER_MIME}' and trashed = false"
        )
        result = self._execute(
            lambda: self._service.files().list(
                q=query,
                fields="files(id,name)",
                pageSize=10,
                supportsAllDrives=True,
                includeItemsFromAllDrives=True,
            ),
            "find_folder",
        )
        files = result.get("files", [])
        return files[0]["id"] if files else None

    def _create_folder(self, name: str, parent_id: str) -> str:
        body = {"name": name, "mimeType": FOLDER_MIME, "parents": [parent_id]}
        created = self._execute(
            lambda: self._service.files().create(body=body, fields="id", supportsAllDrives=True),
            "create_folder",
        )
        log.info("created Drive folder", extra={"folder": name, "folder_id": created["id"]})
        return str(created["id"])

    def ensure_layout(self) -> DriveLayout:
        """Resolve (and create if necessary) the pending/uploaded folders. Cached after the first call."""
        if self._layout is not None:
            return self._layout

        root_id = self._settings.google_drive_folder_id
        try:
            root = self._execute(
                lambda: self._service.files().get(fileId=root_id, fields="id,name,mimeType", supportsAllDrives=True),
                "get_root",
            )
        except NotFoundError as exc:
            raise NotFoundError(
                f"Drive folder {root_id} not found, or it is not shared with the service account "
                f"({self.service_account_email()}). Share it with that address as Editor."
            ) from exc
        if root.get("mimeType") != FOLDER_MIME:
            raise PermanentError(f"GOOGLE_DRIVE_FOLDER_ID {root_id} is not a folder")

        ids: dict[str, str] = {}
        for name in (self._settings.pending_folder_name, self._settings.uploaded_folder_name):
            ids[name] = self._find_folder(name, root_id) or self._create_folder(name, root_id)

        self._layout = DriveLayout(
            root_id=root_id,
            pending_id=ids[self._settings.pending_folder_name],
            uploaded_id=ids[self._settings.uploaded_folder_name],
        )
        return self._layout

    def invalidate_layout(self) -> None:
        """Forget cached folder ids (e.g. after a folder was deleted/renamed)."""
        self._layout = None

    def service_account_email(self) -> str:
        try:
            data = json.loads(self._settings.google_service_account_file.read_text(encoding="utf-8"))
            return str(data.get("client_email", "<unknown>"))
        except (OSError, ValueError):
            return "<unknown>"

    # -------------------------------------------------------------------- reads
    def list_pending_videos(self) -> list[DriveFile]:
        """All non-folder files in ``pending/``, oldest first. Filtering to .mp4 is the caller's job."""
        layout = self.ensure_layout()
        query = f"'{layout.pending_id}' in parents and trashed = false and mimeType != '{FOLDER_MIME}'"
        files: list[DriveFile] = []
        page_token: str | None = None
        while True:
            token = page_token  # bind for the lambda
            result = self._execute(
                lambda t=token: self._service.files().list(
                    q=query,
                    fields=f"nextPageToken,files({_FILE_FIELDS})",
                    orderBy="createdTime",
                    pageSize=100,
                    pageToken=t,
                    supportsAllDrives=True,
                    includeItemsFromAllDrives=True,
                ),
                "list_pending",
            )
            files.extend(_file_from_api(item) for item in result.get("files", []))
            page_token = result.get("nextPageToken")
            if not page_token:
                return files

    def list_uploaded_md5s(self) -> set[str]:
        """Content hashes of every file already in ``uploaded/``.

        A second, Drive-side record of what has been posted, independent of the local
        database. Errors propagate on purpose: if we cannot check, the caller must not
        assume a file is new.
        """
        layout = self.ensure_layout()
        query = f"'{layout.uploaded_id}' in parents and trashed = false and mimeType != '{FOLDER_MIME}'"
        hashes: set[str] = set()
        page_token: str | None = None
        while True:
            token = page_token
            result = self._execute(
                lambda t=token: self._service.files().list(
                    q=query,
                    fields="nextPageToken,files(md5Checksum)",
                    pageSize=1000,
                    pageToken=t,
                    supportsAllDrives=True,
                    includeItemsFromAllDrives=True,
                ),
                "list_uploaded",
            )
            hashes.update(item["md5Checksum"] for item in result.get("files", []) if item.get("md5Checksum"))
            page_token = result.get("nextPageToken")
            if not page_token:
                return hashes

    def find_captions_file(self) -> DriveFile | None:
        """Locate captions.csv in the root folder (newest wins if there are several)."""
        layout = self.ensure_layout()
        query = (
            f"name = '{_escape(self._settings.captions_filename)}' and '{layout.root_id}' in parents "
            "and trashed = false"
        )
        result = self._execute(
            lambda: self._service.files().list(
                q=query,
                fields=f"files({_FILE_FIELDS})",
                orderBy="modifiedTime desc",
                pageSize=5,
                supportsAllDrives=True,
                includeItemsFromAllDrives=True,
            ),
            "find_captions",
        )
        files = result.get("files", [])
        return _file_from_api(files[0]) if files else None

    def download_bytes(self, file: DriveFile) -> bytes:
        """Download a small file into memory (Google Sheets are exported as CSV)."""
        if file.mime_type == SHEET_MIME:
            data = self._execute(
                lambda: self._service.files().export_media(fileId=file.id, mimeType="text/csv"), "export_csv"
            )
        else:
            data = self._execute(
                lambda: self._service.files().get_media(fileId=file.id, supportsAllDrives=True), "download_small"
            )
        return data if isinstance(data, bytes) else bytes(data)

    def download_video(self, file: DriveFile, dest: Path) -> Path:
        """Stream a video to ``dest`` in chunks, verifying size and MD5 against Drive's metadata."""

        def attempt() -> Path:
            part = dest.with_name(dest.name + ".part")
            try:
                request = self._service.files().get_media(fileId=file.id, supportsAllDrives=True)
                with part.open("wb") as fh:
                    downloader = MediaIoBaseDownload(fh, request, chunksize=_DOWNLOAD_CHUNK)
                    done = False
                    while not done:
                        _, done = downloader.next_chunk()
            except HttpError as exc:
                raise translate_http_error(exc, "download_video") from exc
            except _NETWORK_ERRORS as exc:
                raise TransientError(f"Drive download_video: network error: {exc}") from exc

            if file.size is not None and part.stat().st_size != file.size:
                raise TransientError(f"download size mismatch ({part.stat().st_size} != {file.size}); will retry")
            if file.md5:
                digest = hashlib.md5()  # noqa: S324 - integrity check against Drive's own md5, not security
                with part.open("rb") as fh:
                    for block in iter(lambda: fh.read(1024 * 1024), b""):
                        digest.update(block)
                if digest.hexdigest() != file.md5:
                    raise TransientError("download checksum mismatch; will retry")
            part.replace(dest)
            return dest

        return self._retry.call(attempt, op="drive.download_video")

    # ------------------------------------------------------------------- writes
    def stamp_published(self, file_id: str, media_id: str | None, when: datetime) -> None:
        """Record "already posted" on the Drive file itself (custom ``appProperties``).

        Idempotent. These properties are private to this service account, so they are
        invisible to other users and never show up in the Drive UI.
        """
        props = {STAMP_MEDIA_ID_KEY: media_id or "unknown", STAMP_POSTED_AT_KEY: to_iso(when)}
        self._execute(
            lambda: self._service.files().update(
                fileId=file_id, body={"appProperties": props}, fields="id", supportsAllDrives=True
            ),
            "stamp_published",
        )

    def move_to_uploaded(self, file_id: str) -> None:
        """Move a file from ``pending/`` to ``uploaded/`` (idempotent)."""
        layout = self.ensure_layout()
        meta = self._execute(
            lambda: self._service.files().get(fileId=file_id, fields="id,parents", supportsAllDrives=True),
            "get_parents",
        )
        parents: list[str] = meta.get("parents", [])
        if layout.uploaded_id in parents and layout.pending_id not in parents:
            return  # already there
        remove = layout.pending_id if layout.pending_id in parents else ",".join(parents)
        self._execute(
            lambda: self._service.files().update(
                fileId=file_id,
                addParents=layout.uploaded_id,
                removeParents=remove,
                fields="id,parents",
                supportsAllDrives=True,
            ),
            "move_file",
        )
