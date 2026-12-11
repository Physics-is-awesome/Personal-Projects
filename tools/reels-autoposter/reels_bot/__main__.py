"""Command-line entry point: ``python -m reels_bot <command>``.

Commands
--------
run           Start the long-running service (default).
once          Run a single scan + publish pass, then exit.
check         Verify Drive access, captions.csv and the Instagram token, then exit.
status        Show queue counts, recent uploads and recent failures.
retry-failed  Re-queue videos that ended up in ``failed`` (add --include-invalid for ``invalid`` too).
health        Exit 0 if the service completed a cycle recently (used by Docker HEALTHCHECK).
"""

from __future__ import annotations

import argparse
import logging
import signal
import sys
from datetime import timedelta
from types import FrameType

from . import __version__
from .captions import CaptionStore
from .config import Settings
from .db import Database
from .drive import DriveClient
from .errors import ConfigError, ReelsBotError
from .instagram import InstagramClient
from .locking import instance_lock
from .logging_setup import setup_logging
from .publisher import ReelPublisher
from .retry import RetryPolicy, Retryer
from .service import HEARTBEAT_KEY, ReelsService
from .timeutil import from_iso, to_iso, utc_now

log = logging.getLogger("reels_bot.cli")


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="reels_bot", description="Google Drive -> Instagram Reels autoposter")
    parser.add_argument("--version", action="version", version=f"%(prog)s {__version__}")
    parser.add_argument("--env-file", help="path to a .env file (default: ./.env if present)")
    sub = parser.add_subparsers(dest="command")
    sub.add_parser("run", help="run the service continuously (default)")
    sub.add_parser("once", help="run one scan/publish pass and exit")
    sub.add_parser("check", help="verify Drive + Instagram configuration and exit")
    sub.add_parser("status", help="show queue status")
    sub.add_parser("health", help="exit 0 if the service is alive (for Docker HEALTHCHECK)")
    retry = sub.add_parser("retry-failed", help="re-queue failed videos")
    retry.add_argument("--include-invalid", action="store_true", help="also re-queue videos marked invalid")
    return parser


def _build_service(settings: Settings, db: Database) -> tuple[ReelsService, DriveClient, InstagramClient, CaptionStore]:
    retryer = Retryer(RetryPolicy(max_attempts=settings.http_retries))
    drive = DriveClient(settings, retryer)
    instagram = InstagramClient(settings, retryer)
    captions = CaptionStore(drive, footer=settings.caption_footer)
    publisher = ReelPublisher(settings, db, drive, instagram, captions)
    service = ReelsService(settings, db, drive, instagram, publisher, captions)
    return service, drive, instagram, captions


def _install_signal_handlers(service: ReelsService) -> None:
    def handler(signum: int, _frame: FrameType | None) -> None:
        log.info("shutdown requested", extra={"signal": signal.Signals(signum).name})
        service.request_stop()

    signal.signal(signal.SIGINT, handler)
    signal.signal(signal.SIGTERM, handler)


# ------------------------------------------------------------------- commands
def cmd_run(settings: Settings, *, once: bool) -> int:
    with instance_lock(settings.database_path):
        db = Database(settings.database_path)
        try:
            service, *_ = _build_service(settings, db)
            _install_signal_handlers(service)
            if once:
                report = service.run_once()
                log.info("single pass finished", extra={"published": report.published, "failed": report.failed})
            else:
                service.run_forever()
        finally:
            db.close()
    return 0


def cmd_check(settings: Settings) -> int:
    db = Database(":memory:")  # no state needed; do not touch the real database
    ok = True
    try:
        _, drive, instagram, captions = _build_service(settings, db)

        layout = drive.ensure_layout()
        print(f"[ok] Drive folder reachable (pending={layout.pending_id}, uploaded={layout.uploaded_id})")
        pending = [f for f in drive.list_pending_videos() if f.name.lower().endswith(".mp4")]
        print(f"[ok] {len(pending)} .mp4 file(s) waiting in {settings.pending_folder_name}/")

        captions.refresh()
        meta = drive.find_captions_file()
        print(f"[ok] {settings.captions_filename} found" if meta else f"[!!] {settings.captions_filename} NOT found")
        ok &= meta is not None

        quota = instagram.get_publishing_quota()
        if quota is None:
            print("[ok] Instagram token accepted (quota not reported)")
        else:
            print(f"[ok] Instagram token accepted; publishing quota used {quota.used}/{quota.total} in the last 24h")
    except ReelsBotError as exc:
        print(f"[!!] {type(exc).__name__}: {exc}")
        ok = False
    finally:
        db.close()
    return 0 if ok else 1


def cmd_status(settings: Settings) -> int:
    db = Database(settings.database_path)
    try:
        stats = db.stats()
        print("Queue summary:")
        for status in ("queued", "processing", "published", "failed", "invalid", "duplicate"):
            print(f"  {status:<11} {stats.get(status, 0)}")

        published = db.recent_published()
        if published:
            print("\nRecent uploads:")
            for v in published:
                moved = "moved" if v.drive_moved else "NOT MOVED"
                print(f"  {to_iso(v.uploaded_at) if v.uploaded_at else '-':<21} {v.filename}  media_id={v.instagram_media_id}  [{moved}]")

        failures = db.recent_failures()
        if failures:
            print("\nRecent failures:")
            for f in failures:
                kind = "retryable" if f["retryable"] else "permanent"
                print(f"  {f['occurred_at']} {f['filename']} [{f['stage']}/{f['error_type']}, {kind}] {f['message'][:110]}")

        beat = db.get_state(HEARTBEAT_KEY)
        print(f"\nLast service cycle: {beat or 'never'}")
    finally:
        db.close()
    return 0


def cmd_retry_failed(settings: Settings, include_invalid: bool) -> int:
    db = Database(settings.database_path)
    try:
        count = db.requeue_failed(utc_now(), include_invalid=include_invalid)
        print(f"Re-queued {count} video(s).")
    finally:
        db.close()
    return 0


def cmd_health(settings: Settings) -> int:
    """Healthy if the loop completed a cycle within 3 polling intervals (+15 min for long uploads)."""
    db = Database(settings.database_path)
    try:
        beat = db.get_state(HEARTBEAT_KEY)
    finally:
        db.close()
    if not beat:
        print("no heartbeat yet")
        return 1
    age = utc_now() - from_iso(beat)
    limit = timedelta(seconds=3 * settings.polling_interval + 900)
    print(f"last cycle {int(age.total_seconds())}s ago (limit {int(limit.total_seconds())}s)")
    return 0 if age <= limit else 1


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        settings = Settings.from_env(env_file=args.env_file)
    except ConfigError as exc:
        print(f"Configuration error: {exc}", file=sys.stderr)
        return 2
    setup_logging(settings)

    command = args.command or "run"
    try:
        if command == "run":
            return cmd_run(settings, once=False)
        if command == "once":
            return cmd_run(settings, once=True)
        if command == "check":
            return cmd_check(settings)
        if command == "status":
            return cmd_status(settings)
        if command == "retry-failed":
            return cmd_retry_failed(settings, args.include_invalid)
        if command == "health":
            return cmd_health(settings)
    except ReelsBotError as exc:
        log.critical("fatal error", extra={"error": str(exc), "error_type": type(exc).__name__})
        return 1
    return 2  # pragma: no cover


if __name__ == "__main__":
    sys.exit(main())
