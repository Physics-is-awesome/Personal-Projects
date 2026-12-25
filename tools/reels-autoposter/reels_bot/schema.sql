-- Reels Autoposter database schema (SQLite). Applied idempotently at startup.
-- All timestamps are UTC, formatted YYYY-MM-DDTHH:MM:SSZ (fixed width, so
-- lexicographic order == chronological order).

CREATE TABLE IF NOT EXISTS schema_version (
    version INTEGER NOT NULL
);

-- One row per video discovered in Drive. Doubles as the persistent queue.
CREATE TABLE IF NOT EXISTS videos (
    id                  INTEGER PRIMARY KEY AUTOINCREMENT,
    drive_file_id       TEXT    NOT NULL UNIQUE,            -- duplicate guard #1: same Drive file
    filename            TEXT    NOT NULL,
    md5                 TEXT,                               -- Drive md5Checksum; duplicate guard #2: same content
    size_bytes          INTEGER,
    caption             TEXT    NOT NULL DEFAULT '',        -- final caption (text + hashtags) used for the post
    status              TEXT    NOT NULL
                        CHECK (status IN ('queued','processing','published','failed','invalid','duplicate')),
    scheduled_for       TEXT,                               -- scheduling mode: when this video should go out
    attempts            INTEGER NOT NULL DEFAULT 0,         -- failed attempts so far
    next_attempt_at     TEXT,                               -- backoff: do not retry before this time
    container_id        TEXT,                               -- Instagram container (lets a restart resume safely)
    instagram_media_id  TEXT,                               -- id of the published Reel
    uploaded_at         TEXT,                               -- when it was published
    drive_moved         INTEGER NOT NULL DEFAULT 0,         -- 1 once moved from /pending to /uploaded
    last_error          TEXT,
    created_at          TEXT    NOT NULL,
    updated_at          TEXT    NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_videos_status_schedule ON videos (status, scheduled_for);
CREATE INDEX IF NOT EXISTS idx_videos_md5 ON videos (md5);

-- Hard guarantee against double-posting identical content, even if code has a bug.
CREATE UNIQUE INDEX IF NOT EXISTS idx_videos_published_md5
    ON videos (md5) WHERE status = 'published' AND md5 IS NOT NULL;

-- Every failed attempt, kept for diagnosis (never pruned automatically).
CREATE TABLE IF NOT EXISTS failures (
    id           INTEGER PRIMARY KEY AUTOINCREMENT,
    video_id     INTEGER NOT NULL REFERENCES videos (id) ON DELETE CASCADE,
    occurred_at  TEXT    NOT NULL,
    stage        TEXT    NOT NULL,                          -- e.g. upload, drive_move, validation
    error_type   TEXT    NOT NULL,
    message      TEXT    NOT NULL,
    retryable    INTEGER NOT NULL DEFAULT 0
);

CREATE INDEX IF NOT EXISTS idx_failures_video ON failures (video_id, occurred_at);

-- Small key/value store: rate-limit pause, heartbeat for the health check, ...
CREATE TABLE IF NOT EXISTS state (
    key         TEXT PRIMARY KEY,
    value       TEXT NOT NULL,
    updated_at  TEXT NOT NULL
);
