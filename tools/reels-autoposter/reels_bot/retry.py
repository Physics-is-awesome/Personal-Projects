"""Retry with exponential backoff + jitter for transient failures."""

from __future__ import annotations

import logging
import random
import time
from collections.abc import Callable
from dataclasses import dataclass
from typing import TypeVar

from .errors import TransientError

T = TypeVar("T")
log = logging.getLogger(__name__)


@dataclass(frozen=True, slots=True)
class RetryPolicy:
    """How aggressively to retry a *single API call* inside one cycle.

    Longer-horizon retries (minutes/hours) are handled by the service through
    ``next_attempt_at`` in SQLite so they survive restarts.
    """

    max_attempts: int = 4
    base_delay: float = 1.0
    max_delay: float = 60.0
    jitter: float = 0.25  # +/- fraction of the computed delay
    max_inline_wait: float = 120.0  # if the server asks for longer, give up and let the caller defer


class Retryer:
    """Callable wrapper that re-runs a function while it raises :class:`TransientError`."""

    def __init__(
        self,
        policy: RetryPolicy,
        *,
        sleep: Callable[[float], None] = time.sleep,
        rng: random.Random | None = None,
    ) -> None:
        self._policy = policy
        self._sleep = sleep
        self._rng = rng or random.Random()

    def delay_for(self, attempt: int) -> float:
        """Backoff delay (seconds) after the ``attempt``-th failure (1-based)."""
        p = self._policy
        delay = min(p.max_delay, p.base_delay * (2 ** (attempt - 1)))
        spread = delay * p.jitter
        return max(0.0, delay + self._rng.uniform(-spread, spread))

    def call(self, fn: Callable[[], T], *, op: str) -> T:
        """Run ``fn`` and retry on :class:`TransientError`.

        Non-transient exceptions propagate immediately. When the attempt budget
        is spent, or the server asks for a wait longer than ``max_inline_wait``,
        the last error is re-raised so the caller can defer the work.
        """
        attempt = 1
        while True:
            try:
                return fn()
            except TransientError as exc:
                if attempt >= self._policy.max_attempts:
                    raise
                delay = self.delay_for(attempt)
                if exc.retry_after is not None:
                    if exc.retry_after > self._policy.max_inline_wait:
                        raise
                    delay = max(delay, exc.retry_after)
                log.warning(
                    "transient failure, will retry",
                    extra={"op": op, "attempt": attempt, "delay_s": round(delay, 2), "error": str(exc)},
                )
                self._sleep(delay)
                attempt += 1
