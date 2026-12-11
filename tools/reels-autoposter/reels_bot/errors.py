"""Exception hierarchy.

The class of an exception drives *what the service does next*:

* ``TransientError``  -> retry later (network blip, 5xx, "media not ready" ...).
* ``RateLimitError``  -> a ``TransientError`` that pauses the whole pipeline and
  does **not** count against the video's attempt budget.
* ``AuthError``       -> credentials/permissions are broken; pause and alert.
* ``InvalidVideoError`` -> the file itself is unusable; never retried.
* ``PermanentError``  -> anything else that retrying will not fix.
"""

from __future__ import annotations


class ReelsBotError(Exception):
    """Base class for every error raised intentionally by this project."""


class ConfigError(ReelsBotError):
    """Invalid or missing configuration."""


class InstanceLockError(ReelsBotError):
    """Another instance already holds the database lock."""


class InvalidCaptionsError(ReelsBotError):
    """captions.csv could not be parsed or is missing required columns."""


class TransientError(ReelsBotError):
    """A failure that is expected to go away if we try again later."""

    def __init__(self, message: str, *, retry_after: float | None = None) -> None:
        super().__init__(message)
        #: Seconds the remote side asked us to wait, if it told us.
        self.retry_after = retry_after


class RateLimitError(TransientError):
    """The remote API told us to slow down."""


class NotReadyError(TransientError):
    """Instagram says the media container is not ready to publish yet."""


class ContainerExpiredError(TransientError):
    """The Instagram container expired (24h) and a fresh one must be created."""


class PermanentError(ReelsBotError):
    """A failure that retrying will not fix without human intervention."""


class AuthError(PermanentError):
    """Token / credential / permission problem. Needs operator action."""


class InvalidVideoError(PermanentError):
    """The video file is unusable (wrong type, empty, rejected by Instagram)."""


class NotFoundError(PermanentError):
    """A Drive file or folder no longer exists (or is not shared with us)."""


class DuplicateUploadError(PermanentError):
    """The same video content has already been uploaded."""
