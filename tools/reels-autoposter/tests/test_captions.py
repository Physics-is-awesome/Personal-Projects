from __future__ import annotations

import pytest

from reels_bot.captions import (
    MAX_CAPTION_CHARS,
    MAX_HASHTAGS,
    CaptionStore,
    caption_key,
    compose_caption,
    normalize_hashtags,
    parse_captions_csv,
)
from reels_bot.errors import InvalidCaptionsError


def test_normalize_hashtags_handles_mixed_separators_and_duplicates() -> None:
    assert normalize_hashtags("#One two, #Three;four  ONE") == ["#One", "#two", "#Three", "#four"]


def test_normalize_hashtags_empty() -> None:
    assert normalize_hashtags("") == []
    assert normalize_hashtags("  ,, ; ") == []


def test_compose_caption_joins_with_blank_line() -> None:
    out = compose_caption("Hello world", "a b")
    assert out.text == "Hello world\n\n#a #b"
    assert out.warnings == ()


def test_compose_caption_without_hashtags_or_body() -> None:
    assert compose_caption("Just text", "").text == "Just text"
    assert compose_caption("", "x").text == "#x"


def test_compose_caption_limits_hashtags() -> None:
    tags = " ".join(f"t{i}" for i in range(MAX_HASHTAGS + 5))
    out = compose_caption("hi", tags)
    assert out.text.count("#") == MAX_HASHTAGS
    assert any("hashtags" in w for w in out.warnings)


def test_compose_caption_truncates_long_body_but_keeps_hashtags() -> None:
    out = compose_caption("x" * 5000, "keep me")
    assert len(out.text) <= MAX_CAPTION_CHARS
    assert out.text.endswith("#keep #me")
    assert any("truncated" in w for w in out.warnings)


def test_caption_key_is_case_and_extension_insensitive() -> None:
    assert caption_key(" Video.MP4 ") == caption_key("video") == "video"


def test_parse_csv_basic() -> None:
    raw = 'filename,caption,hashtags\nA.mp4,"Hello, world","#a #b"\nb,Plain,\n'
    entries = parse_captions_csv(raw)
    assert entries["a"].caption == "Hello, world"
    assert entries["a"].hashtags == "#a #b"
    assert entries["b"].hashtags == ""


def test_parse_csv_multiline_caption_and_bom() -> None:
    raw = "﻿filename,caption,hashtags\nv.mp4,\"line1\nline2\",x\n".encode("utf-8")
    entries = parse_captions_csv(raw)
    assert entries["v"].caption == "line1\nline2"


def test_parse_csv_header_is_case_insensitive() -> None:
    entries = parse_captions_csv("Filename,Caption,HASHTAGS\nv.mp4,c,h\n")
    assert "v" in entries


def test_parse_csv_missing_column_raises() -> None:
    with pytest.raises(InvalidCaptionsError, match="hashtags"):
        parse_captions_csv("filename,caption\nv.mp4,c\n")


def test_parse_csv_empty_is_ok() -> None:
    assert parse_captions_csv("") == {}
    assert parse_captions_csv(b"   \n") == {}


def test_parse_csv_last_duplicate_wins() -> None:
    entries = parse_captions_csv("filename,caption,hashtags\nv.mp4,first,\nV.MP4,second,\n")
    assert entries["v"].caption == "second"


class _Source:
    def __init__(self, text: str | None) -> None:
        self.text = text
        self.downloads = 0

    def find_captions_file(self):  # type: ignore[no-untyped-def]
        from reels_bot.models import DriveFile

        if self.text is None:
            return None
        return DriveFile("1", "captions.csv", "text/csv", md5=str(hash(self.text)))

    def download_bytes(self, file):  # type: ignore[no-untyped-def]
        self.downloads += 1
        return (self.text or "").encode()


def test_store_only_redownloads_when_file_changes() -> None:
    src = _Source("filename,caption,hashtags\nv.mp4,hi,x\n")
    store = CaptionStore(src)  # type: ignore[arg-type]
    store.refresh()
    store.refresh()
    assert src.downloads == 1
    src.text = "filename,caption,hashtags\nv.mp4,changed,x\n"
    store.refresh()
    assert src.downloads == 2
    assert store.lookup("v.mp4").caption == "changed"  # type: ignore[union-attr]


def test_store_keeps_last_good_copy_when_csv_becomes_invalid_or_missing() -> None:
    src = _Source("filename,caption,hashtags\nv.mp4,hi,x\n")
    store = CaptionStore(src)  # type: ignore[arg-type]
    store.refresh()
    src.text = "oops,not,right\n1,2,3\n"
    store.refresh()
    assert store.lookup("v.mp4") is not None
    src.text = None
    store.refresh()
    assert store.lookup("v.mp4") is not None


def test_store_render_for_missing_returns_none() -> None:
    store = CaptionStore(_Source("filename,caption,hashtags\n"))  # type: ignore[arg-type]
    store.refresh()
    assert store.render_for("nope.mp4") is None


# ------------------------------------------------------------------- footer
FOOTER = "See full video at YouTube channel in bio"


def test_footer_goes_between_caption_and_hashtags() -> None:
    out = compose_caption("Hello world", "a b", FOOTER)
    assert out.text == f"Hello world\n\n{FOOTER}\n\n#a #b"


def test_footer_alone_when_no_caption_and_no_hashtags() -> None:
    assert compose_caption("", "", FOOTER).text == FOOTER


def test_footer_with_hashtags_but_no_caption() -> None:
    assert compose_caption("", "x", FOOTER).text == f"{FOOTER}\n\n#x"


def test_footer_is_not_added_twice_if_caption_already_has_it() -> None:
    out = compose_caption(f"Great clip! {FOOTER.upper()}", "x", FOOTER)
    assert out.text.lower().count(FOOTER.lower()) == 1


def test_no_footer_means_unchanged_behaviour() -> None:
    assert compose_caption("Hello", "a", "").text == "Hello\n\n#a"
    assert compose_caption("Hello", "a").text == "Hello\n\n#a"


def test_footer_and_hashtags_survive_truncation_of_a_long_caption() -> None:
    out = compose_caption("x" * 5000, "keep me", FOOTER)
    assert len(out.text) <= MAX_CAPTION_CHARS
    assert FOOTER in out.text and out.text.endswith("#keep #me")
    assert any("truncated" in w for w in out.warnings)


def test_store_appends_footer_to_every_caption() -> None:
    store = CaptionStore(_Source("filename,caption,hashtags\nv.mp4,hi,x\n"), footer=FOOTER)  # type: ignore[arg-type]
    store.refresh()
    assert store.render_for("v.mp4").text == f"hi\n\n{FOOTER}\n\n#x"  # type: ignore[union-attr]
    assert store.compose(None).text == FOOTER  # a video with no CSV row still gets the footer
