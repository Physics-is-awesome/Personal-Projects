"""Single-instance guard: two bots sharing one database could double-post."""

from __future__ import annotations

from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path

from .errors import InstanceLockError


@contextmanager
def instance_lock(database_path: Path) -> Iterator[None]:
    """Hold an exclusive advisory lock on ``<database>.lock`` for the duration of the block.

    Uses ``fcntl.flock`` (Linux/macOS, i.e. Docker). On platforms without
    ``fcntl`` (Windows) or for in-memory databases the guard is skipped.
    """
    if str(database_path) == ":memory:":
        yield
        return
    try:
        import fcntl
    except ImportError:  # pragma: no cover - Windows
        yield
        return

    lock_path = Path(str(database_path) + ".lock")
    lock_path.parent.mkdir(parents=True, exist_ok=True)
    with lock_path.open("w") as handle:
        try:
            fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError as exc:
            raise InstanceLockError(
                f"another reels-autoposter instance is already using {database_path} (lock: {lock_path})"
            ) from exc
        try:
            yield
        finally:
            fcntl.flock(handle, fcntl.LOCK_UN)
