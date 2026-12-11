from __future__ import annotations

import random

import pytest

from reels_bot.errors import PermanentError, RateLimitError, TransientError
from reels_bot.retry import RetryPolicy, Retryer


def make(policy: RetryPolicy | None = None) -> tuple[Retryer, list[float]]:
    sleeps: list[float] = []
    return Retryer(policy or RetryPolicy(jitter=0), sleep=sleeps.append, rng=random.Random(0)), sleeps


def test_returns_value_without_retry() -> None:
    r, sleeps = make()
    assert r.call(lambda: 42, op="t") == 42
    assert sleeps == []


def test_retries_transient_then_succeeds_with_exponential_backoff() -> None:
    r, sleeps = make(RetryPolicy(max_attempts=4, base_delay=1, jitter=0))
    calls = {"n": 0}

    def flaky() -> str:
        calls["n"] += 1
        if calls["n"] < 4:
            raise TransientError("boom")
        return "ok"

    assert r.call(flaky, op="t") == "ok"
    assert sleeps == [1, 2, 4]


def test_gives_up_after_max_attempts() -> None:
    r, sleeps = make(RetryPolicy(max_attempts=3, base_delay=1, jitter=0))

    def always() -> None:
        raise TransientError("nope")

    with pytest.raises(TransientError):
        r.call(always, op="t")
    assert len(sleeps) == 2


def test_permanent_errors_are_not_retried() -> None:
    r, sleeps = make()
    calls = {"n": 0}

    def bad() -> None:
        calls["n"] += 1
        raise PermanentError("fatal")

    with pytest.raises(PermanentError):
        r.call(bad, op="t")
    assert calls["n"] == 1 and sleeps == []


def test_retry_after_is_respected_when_short() -> None:
    r, sleeps = make(RetryPolicy(max_attempts=2, base_delay=1, jitter=0, max_inline_wait=60))
    calls = {"n": 0}

    def limited() -> str:
        calls["n"] += 1
        if calls["n"] == 1:
            raise RateLimitError("slow down", retry_after=30)
        return "ok"

    assert r.call(limited, op="t") == "ok"
    assert sleeps == [30]


def test_long_retry_after_is_deferred_to_caller() -> None:
    r, sleeps = make(RetryPolicy(max_attempts=5, max_inline_wait=60, jitter=0))

    def limited() -> None:
        raise RateLimitError("later", retry_after=3600)

    with pytest.raises(RateLimitError):
        r.call(limited, op="t")
    assert sleeps == []


def test_delay_is_capped_and_jittered() -> None:
    r = Retryer(RetryPolicy(base_delay=10, max_delay=30, jitter=0.25), rng=random.Random(1))
    for attempt in range(1, 10):
        assert 0 <= r.delay_for(attempt) <= 30 * 1.25
