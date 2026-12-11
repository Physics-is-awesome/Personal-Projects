"""captions.csv parsing, caption composition, and a cached lookup store.

Expected CSV columns (header row required, case-insensitive)::

    filename,caption,hashtags
    morning_routine.mp4,"Start your day right ☀️","#morning #routine, wellness"

* ``filename`` is matched case-insensitively; the ``.mp4`` extension is optional.
* ``hashtags`` may be separated by spaces, commas or semicolons, with or without ``#``.
"""

from __future__ import annotations

import io
import logging
import re
from dataclasses import dataclass
from typing import Protocol

import pandas as pd

from .errors import InvalidCaptionsError
from .models import DriveFile

log = logging.getLogger(__name__)

MAX_CAPTION_CHARS = 2200
MAX_HASHTAGS = 30
REQUIRED_COLUMNS = ("filename", "caption", "hashtags")

_TAG_SPLIT = re.compile(r"[,\s;#]+")
_TAG_STRIP = re.compile(r"[^\w]", re.UNICODE)


@dataclass(frozen=True, slots=True)
class CaptionEntry:
    """One row of captions.csv."""

    filename: str
    caption: str
    hashtags: str


@dataclass(frozen=True, slots=True)
class ComposedCaption:
    """Final caption text plus any adjustments we had to make."""

    text: str
    warnings: tuple[str, ...] = ()


def caption_key(filename: str) -> str:
    """Normalized lookup key: trimmed, lower-cased, without a trailing ``.mp4``."""
    name = filename.strip().lower()
    return name[: -len(".mp4")] if name.endswith(".mp4") else name


def normalize_hashtags(raw: str) -> list[str]:
    """Split on spaces/commas/semicolons, force a leading ``#``, drop junk, de-duplicate."""
    tags: list[str] = []
    seen: set[str] = set()
    for token in _TAG_SPLIT.split(raw or ""):
        cleaned = _TAG_STRIP.sub("", token)
        if not cleaned:
            continue
        tag = f"#{cleaned}"
        if tag.lower() not in seen:
            seen.add(tag.lower())
            tags.append(tag)
    return tags


def compose_caption(caption: str, hashtags: str, footer: str = "") -> ComposedCaption:
    """Build the final Instagram caption.

    Layout (blank line between each non-empty part)::

        <caption from captions.csv>

        <footer, e.g. "See full video at YouTube channel in bio">

        #hashtag #hashtag

    Instagram's 2,200 character / 30 hashtag limits are enforced. When the text is
    too long only the *body* is trimmed; the footer and hashtags are always kept.
    The footer is skipped if the caption already contains it (case-insensitive),
    so it never appears twice.
    """
    warnings: list[str] = []
    tags = normalize_hashtags(hashtags)
    if len(tags) > MAX_HASHTAGS:
        warnings.append(f"{len(tags)} hashtags given; only the first {MAX_HASHTAGS} are used")
        tags = tags[:MAX_HASHTAGS]

    tag_line = " ".join(tags)
    body = (caption or "").strip()
    footer = (footer or "").strip()
    if footer and footer.lower() in body.lower():
        footer = ""  # the author already wrote it into the caption

    def assemble(text: str) -> str:
        return "\n\n".join(part for part in (text, footer, tag_line) if part)

    if body and len(assemble(body)) > MAX_CAPTION_CHARS:
        # Everything that is not the body: footer, hashtags and the separators around them.
        overhead = len(assemble("x")) - 1
        budget = MAX_CAPTION_CHARS - overhead
        warnings.append(f"caption too long ({len(body)} chars); truncated to fit {MAX_CAPTION_CHARS}")
        body = body[: budget - 1].rstrip() + "…" if budget > 0 else ""
    return ComposedCaption(text=assemble(body), warnings=tuple(warnings))


def parse_captions_csv(raw: bytes | str) -> dict[str, CaptionEntry]:
    """Parse captions.csv into ``{caption_key: CaptionEntry}``.

    Raises :class:`InvalidCaptionsError` if the file is malformed or lacks a required column.
    """
    if isinstance(raw, bytes):
        try:
            text = raw.decode("utf-8-sig")  # tolerate the BOM Excel adds
        except UnicodeDecodeError:
            text = raw.decode("cp1252", errors="replace")
    else:
        text = raw.lstrip("﻿")

    if not text.strip():
        return {}

    try:
        frame = pd.read_csv(io.StringIO(text), dtype=str, keep_default_na=False, skipinitialspace=True)
    except (pd.errors.ParserError, pd.errors.EmptyDataError) as exc:
        raise InvalidCaptionsError(f"captions.csv is not valid CSV: {exc}") from exc

    frame.columns = [str(c).strip().lower() for c in frame.columns]
    missing = [c for c in REQUIRED_COLUMNS if c not in frame.columns]
    if missing:
        raise InvalidCaptionsError(f"captions.csv is missing column(s): {', '.join(missing)}")

    entries: dict[str, CaptionEntry] = {}
    for record in frame.to_dict("records"):
        filename = str(record["filename"]).strip()
        if not filename:
            continue
        key = caption_key(filename)
        if key in entries:
            log.warning("duplicate row in captions.csv; the last one wins", extra={"file_name": filename})
        entries[key] = CaptionEntry(
            filename=filename,
            caption=str(record["caption"]).strip(),
            hashtags=str(record["hashtags"]).strip(),
        )
    return entries


class CaptionSource(Protocol):
    """The slice of the Drive client that :class:`CaptionStore` needs."""

    def find_captions_file(self) -> DriveFile | None: ...

    def download_bytes(self, file: DriveFile) -> bytes: ...


class CaptionStore:
    """Caches parsed captions and re-downloads only when the Drive file changes."""

    def __init__(self, source: CaptionSource, footer: str = "") -> None:
        self._source = source
        self._footer = footer  # appended to every caption (see compose_caption)
        self._entries: dict[str, CaptionEntry] = {}
        self._version: str | None = None
        self._warned_missing = False

    def refresh(self) -> None:
        """Re-fetch captions.csv if it changed. Keeps the last good copy on any problem."""
        meta = self._source.find_captions_file()
        if meta is None:
            if not self._warned_missing:
                log.warning("captions.csv not found in the Drive folder; using last known captions")
                self._warned_missing = True
            return
        self._warned_missing = False

        version = meta.md5 or meta.modified_time or str(meta.size)
        if version == self._version:
            return
        raw = self._source.download_bytes(meta)
        try:
            entries = parse_captions_csv(raw)
        except InvalidCaptionsError as exc:
            self._version = version  # don't re-download/re-log until the file changes again
            log.error("captions.csv is invalid; keeping previous captions", extra={"error": str(exc)})
            return
        self._entries = entries
        self._version = version
        log.info("captions.csv loaded", extra={"rows": len(entries)})

    def lookup(self, filename: str) -> CaptionEntry | None:
        """Return the entry for ``filename`` (case-insensitive, extension optional)."""
        return self._entries.get(caption_key(filename))

    def compose(self, entry: CaptionEntry | None) -> ComposedCaption:
        """Final caption for a CSV row (or, with ``entry=None``, just the footer)."""
        if entry is None:
            return compose_caption("", "", self._footer)
        return compose_caption(entry.caption, entry.hashtags, self._footer)

    def render_for(self, filename: str) -> ComposedCaption | None:
        """Composed caption for ``filename`` or ``None`` if it has no row."""
        entry = self.lookup(filename)
        return self.compose(entry) if entry else None
