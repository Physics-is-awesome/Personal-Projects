# Reels Autoposter

Watches a Google Drive folder for new `.mp4` files and publishes each one as an
Instagram Reel through the **official Instagram Graph API**, using the caption and
hashtags from a `captions.csv` in the same folder.

* Python 3.12 · `google-api-python-client` · `requests` · `pandas` · `sqlite3` · `python-dotenv`
* Crash-safe queue in SQLite (restarts never lose work or double-post)
* Optional scheduling mode: *N* posts per day, evenly spaced
* A standard footer line ("See full video at YouTube channel in bio") added to every post
* Rate-limit, network-failure, invalid-file and duplicate handling, with five guards against reposting
* Console + rotating JSON file logs, Docker + Compose included

> **Status:** the code is covered by 190+ unit/integration tests that use in-memory fakes for Drive
> and Instagram. It has **not** been run against live Google or Meta accounts. Do a dry run with a
> throwaway video first (see [First run](#first-run-checklist)).

---

## Contents

1. [How it works](#how-it-works)
2. [Project layout](#project-layout)
3. [Google Drive API setup](#google-drive-api-setup)
4. [Instagram Graph API setup](#instagram-graph-api-setup)
5. [Configuration (.env)](#configuration-env)
6. [captions.csv format](#captionscsv-format)
7. [Running](#running) (local and Docker)
8. [First run checklist](#first-run-checklist)
9. [Scheduling mode](#scheduling-mode)
10. [Database schema](#database-schema)
11. [Error handling and crash safety](#error-handling-and-crash-safety)
12. [Logging](#logging)
13. [Tests](#tests)
14. [Troubleshooting](#troubleshooting)
15. [Known limitations](#known-limitations)

---

## How it works

```
 Google Drive folder                         SQLite (queue + state)             Instagram
 ├── captions.csv   ──┐                    ┌──────────────────────┐
 ├── pending/       ──┼─► scan every 15m ─►│ videos  (queued…)    │
 └── uploaded/  ◄─────┼──── move on success│ failures             │
                      │                    │ state (pause, beat)  │
                      │                    └─────────┬────────────┘
                      │                              │ due now?
                      │          download ◄──────────┤
                      │          create container ───┼─► POST /{ig-id}/media (resumable)
                      │          upload bytes ───────┼─► rupload.facebook.com
                      │          poll status ────────┼─► GET /{container-id}?fields=status_code
                      │          publish ────────────┴─► POST /{ig-id}/media_publish
```

One cycle (a "tick"):

1. **Scan** `pending/` for `.mp4` files not already in the database. New ones are validated, matched to a
   `captions.csv` row, de-duplicated, and queued.
2. **Reconcile** any published video whose Drive move did not complete.
3. **Publish** what is due: everything immediately (default), or one video per schedule slot.

After a successful publish the bot records the Instagram media ID and the timestamp, then moves the file
from `pending/` to `uploaded/`.

---

## Project layout

```
reels-autoposter/
├── reels_bot/
│   ├── __main__.py        CLI: run | once | check | status | retry-failed | health
│   ├── config.py          .env loading and validation
│   ├── service.py         orchestration loop, retry/backoff policy, pause logic
│   ├── publisher.py       one video: download → upload → publish, crash recovery
│   ├── drive.py           Google Drive API client
│   ├── instagram.py       Instagram Graph API client (resumable upload)
│   ├── captions.py        captions.csv parsing (pandas) and caption composition
│   ├── scheduler.py       pure slot arithmetic for scheduling mode
│   ├── db.py + schema.sql SQLite access layer and schema
│   ├── retry.py           exponential backoff with jitter
│   ├── logging_setup.py   structured logging, rotation, secret redaction
│   ├── validation.py      MP4 sanity checks
│   ├── errors.py          exception hierarchy that drives retry decisions
│   ├── locking.py         single-instance guard
│   ├── models.py, protocols.py, timeutil.py
├── tests/                 pytest suite (fakes for Drive/Instagram)
├── Dockerfile
├── docker-compose.yml
├── .env.example
├── captions.example.csv
├── requirements.txt / requirements-dev.txt
└── credentials/           put service-account.json here (git-ignored)
```

---

## Google Drive API setup

The bot authenticates as a **service account** (a robot Google identity), so no browser login is needed
on the server.

1. Open the [Google Cloud Console](https://console.cloud.google.com/) and create (or pick) a project.
2. **APIs & Services → Library →** search **Google Drive API → Enable**.
3. **APIs & Services → Credentials → Create credentials → Service account.** Give it any name, skip the
   optional role/user steps.
4. Open the new service account → **Keys → Add key → Create new key → JSON.** A `.json` file downloads.
5. Save it as `credentials/service-account.json` in this project. **Treat it like a password.**
6. Note the service account's e-mail address (`client_email` in the JSON, looks like
   `name@project.iam.gserviceaccount.com`).
7. In Google Drive, create the working folder and give it this structure:

   ```
   Reels/                  <- the folder whose ID goes in GOOGLE_DRIVE_FOLDER_ID
   ├── captions.csv
   ├── pending/            <- drop your .mp4 files here
   └── uploaded/           <- the bot moves finished files here
   ```

   The bot will create `pending/` and `uploaded/` if they are missing, but creating them yourself is
   cleaner.
8. **Share the `Reels` folder with the service account's e-mail as _Editor_.** Editor access is required
   because the bot moves files between sub-folders.
9. Copy the folder ID from the URL: `https://drive.google.com/drive/folders/<THIS_PART>`.

Notes:

* Shared Drives work too (the client sets `supportsAllDrives`). Add the service account as a member with
  Content-manager access.
* Google Sheets named `captions.csv` are exported as CSV automatically, so you can edit captions in a
  spreadsheet if you prefer.
* Verify the connection at any time with `python -m reels_bot check`.

---

## Instagram Graph API setup

Publishing through the API has real prerequisites. Plan for roughly 30–60 minutes the first time.

### 1. Account requirements

* An Instagram **Professional account** (Business or Creator). Personal accounts cannot publish through
  the API. Switch in the Instagram app: *Settings → Account type and tools → Switch to professional account*.
* For the Facebook Login flow described below, link the Instagram account to a **Facebook Page**
  (*Instagram → Settings → Accounts Center* / *Page* linking).

### 2. Create a Meta app

1. Go to [developers.facebook.com](https://developers.facebook.com/) → **My Apps → Create app** and choose
   the **Business** type (or the "Other" → Business use case, depending on the current wizard).
2. Add the products needed for Instagram publishing (Instagram / Facebook Login for Business).

> ⚠️ **Resumable upload prerequisite.** Meta's documentation states that the resumable video upload
> endpoint this bot uses ("Upload Video to Meta Servers") is available **only to apps that have
> implemented Facebook Login for Business**. If creating a container or uploading fails with a
> permission or feature-availability error, this is the first thing to check. The bot does not
> currently fall back to the `video_url` method (which needs a publicly reachable video URL).
> Docs: <https://developers.facebook.com/documentation/instagram-platform/content-publishing/resumable-uploads>

### 3. Permissions

Request/grant these when generating a token (names can change; check Meta's current docs):

* `instagram_basic`
* `instagram_content_publish`
* `pages_show_list`
* `pages_read_engagement`

While your app is in **development mode**, people with a role on the app (you) can use these permissions
on their own accounts without App Review. Publishing for other people's accounts requires App Review and
Business Verification.

### 4. Get a token and the Instagram account ID

1. Open the [Graph API Explorer](https://developers.facebook.com/tools/explorer/), select your app, and
   **Generate Access Token** with the permissions above (choose the Page and Instagram account when asked).
2. Exchange it for a **long-lived** token (about 60 days):

   ```bash
   curl -G "https://graph.facebook.com/v26.0/oauth/access_token" \
     -d grant_type=fb_exchange_token \
     -d client_id=<APP_ID> \
     -d client_secret=<APP_SECRET> \
     -d fb_exchange_token=<SHORT_LIVED_TOKEN>
   ```

3. Find the Instagram account ID linked to your Page:

   ```bash
   curl -G "https://graph.facebook.com/v26.0/me/accounts" \
     -d fields=name,instagram_business_account \
     -d access_token=<LONG_LIVED_TOKEN>
   ```

   `instagram_business_account.id` is your `INSTAGRAM_ACCOUNT_ID`.
4. Put the long-lived token in `INSTAGRAM_ACCESS_TOKEN`.

**Tokens expire.** The bot does not refresh them (see [limitations](#known-limitations)). When Instagram
rejects the token the bot logs a `CRITICAL` message, pauses publishing (nothing is lost), and retries
every 15 minutes; replace the token in `.env` and restart.

### 5. Limits worth knowing

* **Publishing quota.** Instagram caps API-published posts per rolling 24 hours. Meta's docs mention both
  100 and 50 in different places, so the bot does not hard-code a number: before each publish it reads the
  real limit from `GET /{ig-id}/content_publishing_limit` and pauses for an hour when the quota is used up.
* **Reel format.** The bot only checks that the file is a non-empty MP4 under `MAX_VIDEO_MB`. Codec,
  length and aspect-ratio rules are enforced by Instagram; a rejected video is marked `invalid` with
  Instagram's message, and is not retried. Check Meta's current media requirements before batch-producing videos.
* **API version.** Defaults to `v26.0`; override with `INSTAGRAM_GRAPH_API_VERSION`.

---

## Configuration (.env)

Copy `.env.example` to `.env` and fill it in. Real environment variables take precedence over `.env`.

| Variable | Required | Default | Meaning |
|---|---|---|---|
| `GOOGLE_DRIVE_FOLDER_ID` | yes | – | Root Drive folder (contains `captions.csv`, `pending/`, `uploaded/`) |
| `INSTAGRAM_ACCOUNT_ID` | yes | – | Instagram professional account ID |
| `INSTAGRAM_ACCESS_TOKEN` | yes | – | Long-lived access token |
| `POLLING_INTERVAL` | no | `900` | Scan interval: seconds, or `15m` / `1h` style |
| `DATABASE_PATH` | no | `data/reels.db` | SQLite file |
| `GOOGLE_SERVICE_ACCOUNT_FILE` | no | `credentials/service-account.json` | Service-account key |
| `POSTS_PER_DAY` | no | `0` | `0` = publish immediately; `N` = scheduling mode |
| `POSTING_WINDOW_START` / `_END` | no | `09:00` / `21:00` | Daily window for scheduled posts |
| `TIMEZONE` | no | `UTC` | IANA zone for the window, e.g. `America/New_York` |
| `REQUIRE_CAPTION` | no | `true` | Wait for a `captions.csv` row (`false` = post with just the footer and no caption) |
| `CAPTION_FOOTER` | no | `See full video at YouTube channel in bio` | Line added to **every** post, between caption and hashtags. Set it empty (`CAPTION_FOOTER=`) to disable |
| `MAX_ATTEMPTS` | no | `5` | Failed attempts per video before it is marked `failed` |
| `RETRY_BASE_DELAY` / `RETRY_MAX_DELAY` | no | `300` / `21600` | Backoff in seconds; doubles each failure |
| `HTTP_RETRIES` | no | `4` | Inline retries of a single API call |
| `CONTAINER_POLL_INTERVAL` / `CONTAINER_TIMEOUT` | no | `15` / `900` | Wait for Instagram to process a video |
| `MAX_VIDEO_MB` | no | `1024` | Reject larger files as invalid |
| `DRIVE_PENDING_FOLDER` / `DRIVE_UPLOADED_FOLDER` | no | `pending` / `uploaded` | Sub-folder names |
| `CAPTIONS_FILENAME` | no | `captions.csv` | CSV file name |
| `LOG_LEVEL` / `LOG_FORMAT` | no | `INFO` / `text` | Console `text` or `json`; file log is always JSON |
| `LOG_DIR`, `LOG_MAX_BYTES`, `LOG_BACKUP_COUNT` | no | `logs`, 5 MiB, 5 | Rotating file log |

---

## captions.csv format

Place it in the **root** Drive folder (next to `pending/`). A header row is required (column names are
case-insensitive). See [`captions.example.csv`](captions.example.csv).

```csv
filename,caption,hashtags
morning_routine.mp4,"Start your day right ☀️ 5 habits that changed my mornings","#morning #routine #wellness"
travel_vlog_01.mp4,"Three days in Lisbon in 60 seconds","travel, lisbon, vlog"
recipe_pasta.mp4,"Cacio e pepe, no cream needed.
Save this for later!","#pasta #recipe #foodie #cooking"
```

* `filename` is matched case-insensitively; the `.mp4` extension is optional.
* `hashtags` can be separated by spaces, commas or semicolons, with or without `#`.
* The final caption is the `caption`, then the **footer** (`CAPTION_FOOTER`, by default
  *"See full video at YouTube channel in bio"*), then the normalised hashtags, each separated by a blank line.
  For the first row above, Instagram receives:

  ```
  Start your day right ☀️ 5 habits that changed my mornings

  See full video at YouTube channel in bio

  #morning #routine #wellness
  ```
* The footer is added to every post, including videos with no caption text. It is not added twice if the
  caption already contains it (case-insensitive).
* Instagram's limits (2,200 characters, 30 hashtags) are enforced. If a caption is too long the bot trims the
  caption body only, never the footer or hashtags, and logs a warning.
* Wrap captions containing commas or line breaks in double quotes.
* The file is re-read automatically when it changes. If it becomes invalid, the last good version is kept
  and an error is logged. Edits to a row still apply to videos that are queued but not yet published.
* A video with no row waits (and is re-checked every scan) when `REQUIRE_CAPTION=true`.

---

## Running

### Local (Python 3.12)

```bash
python3.12 -m venv .venv && source .venv/bin/activate
pip install -r requirements.txt
cp .env.example .env            # then edit it
mkdir -p credentials            # put service-account.json here

python -m reels_bot check       # verify Drive + Instagram access
python -m reels_bot run         # start the service (Ctrl+C stops it gracefully)
```

### Docker Compose

```bash
cp .env.example .env            # then edit it
mkdir -p data logs credentials  # create them yourself so they are owned by you, not root
cp /path/to/key.json credentials/service-account.json

docker compose build
docker compose run --rm reels-autoposter check     # verify access first
docker compose up -d
docker compose logs -f
```

* The container runs as `${PUID:-1000}:${PGID:-1000}`; set these if your host user is not UID 1000
  (`id -u` / `id -g`).
* `./data` (database and queue), `./logs` and `./credentials` are bind-mounted, so state survives restarts
  and image rebuilds.
* `docker compose stop` waits up to 2 minutes so an in-flight upload can finish.
* The image has a `HEALTHCHECK` that passes while the service keeps completing cycles.

### Commands

| Command | What it does |
|---|---|
| `run` (default) | Run continuously |
| `once` | One scan + publish pass, then exit (handy for cron) |
| `check` | Verify Drive folder, `captions.csv`, and the Instagram token/quota |
| `status` | Queue counts, recent uploads (with media IDs), recent failures |
| `retry-failed [--include-invalid]` | Put `failed` (and optionally `invalid`) videos back in the queue |
| `health` | Exit 0 if a cycle completed recently (used by Docker) |

Only one instance may use a database at a time (an advisory file lock prevents accidental double runs).

---

## First run checklist

1. `python -m reels_bot check` shows `[ok]` for Drive, `captions.csv` and Instagram.
2. Put **one** short test video in `pending/` and add its row to `captions.csv`.
3. `python -m reels_bot once`: watch the log for `video queued` → `video published`.
4. Confirm the Reel on Instagram, the file in `uploaded/`, and `python -m reels_bot status` showing the media ID.
5. Delete the test Reel if you don't want it, then start the real service.

---

## Scheduling mode

Set `POSTS_PER_DAY=N` to spread posts through the day instead of publishing immediately.

* The window `[POSTING_WINDOW_START, POSTING_WINDOW_END)` in `TIMEZONE` is split into *N* equal intervals;
  one post goes out at the start of each. With `3` and `09:00–21:00`: **09:00, 13:00, 17:00**.
* New videos are assigned the next free slot after those already queued (first in, first out) and get a
  `scheduled_for` timestamp in SQLite, so **the queue survives restarts**.
* The service wakes up for the next slot even if it falls between two scans.
* **After downtime** the oldest overdue video is published right away; the others are re-spaced onto
  upcoming slots rather than posted as a burst.
* Switching from immediate to scheduled mode assigns slots to videos already waiting.
* Daylight-saving changes are handled with the configured IANA time zone.

---

## Database schema

Full DDL: [`reels_bot/schema.sql`](reels_bot/schema.sql) (applied automatically and idempotently at startup).
All timestamps are UTC, formatted `YYYY-MM-DDTHH:MM:SSZ`.

| Table | Purpose |
|---|---|
| `videos` | One row per video; also the persistent queue. Holds status, caption, `scheduled_for`, `attempts`, `next_attempt_at`, `container_id`, **`instagram_media_id`**, **`uploaded_at`**, `drive_moved` |
| `failures` | One row per failed attempt (stage, error type, message, retryable) |
| `state` | Key/value store: rate-limit pause and the health-check heartbeat |
| `schema_version` | For future migrations |

Video status lifecycle:

```
queued ──► processing ──► published
   ▲            │
   │            ├─► queued   (transient error: retry after backoff)
   │            ├─► failed   (attempts exhausted / permanent error)
   │            └─► invalid  (unusable file / rejected by Instagram)
   └── retry-failed         duplicate = same content as another video, never uploaded
```

### How it avoids reposting the same videos

Reposting is blocked by **five independent guards**, so no single failure (a crashed process, a failed Drive
move, even a deleted database) can make it post the same video again:

| # | Guard | Survives losing the database? |
|---|---|---|
| 1 | Each Drive file ID is stored once; a known file is never queued again | no |
| 2 | Content hash (Drive `md5Checksum`) is compared with every queued/in-flight/published video when a file is found... | no |
| 3 | ...and again right before publishing. A unique database index also refuses two *published* rows with the same hash | no |
| 4 | **Drive stamp:** right after a successful post the file is marked in Drive itself (private `appProperties`: media ID + time), *before* it is moved. A stamped file found in `pending/` is recorded as already posted and moved, never re-uploaded | **yes** |
| 5 | **`uploaded/` check:** a new file whose content hash matches anything already in `uploaded/` is skipped as a duplicate. This also catches an old video dropped back into `pending/` or re-uploaded under a new name | **yes** |

Details worth knowing:

* If `uploaded/` cannot be listed (Drive outage), the scan is abandoned and retried next cycle. The bot never
  queues a file it could not check ("fail closed").
* Guards 4 and 5 are what protect you if the SQLite file is lost, for example a Docker container started
  without the `./data` volume. Still, keep that volume: it holds your history and queue.
* Stamping is best-effort. If it fails, the post is still recorded in the database and the file is still moved.
* **To repost a video on purpose,** delete its old copy from `uploaded/` (guard 5 would otherwise skip it as a
  duplicate) and, if it is still in the database, use a fresh copy of the file.

Handy queries:

```bash
sqlite3 data/reels.db "SELECT filename, uploaded_at, instagram_media_id FROM videos WHERE status='published' ORDER BY uploaded_at DESC;"
sqlite3 data/reels.db "SELECT occurred_at, stage, error_type, message FROM failures ORDER BY id DESC LIMIT 20;"
```

---

## Error handling and crash safety

| Situation | Behaviour |
|---|---|
| **API rate limit** (HTTP 429, Meta codes 4/17/32/613/80xxx, Drive `rateLimitExceeded`) | Short waits are honoured inline; otherwise publishing **pauses** (using `Retry-After` if given) and resumes automatically. The video's attempt count is not consumed. The pause survives restarts. |
| **Publishing quota exhausted** | Checked before each publish; pauses for an hour. |
| **Network failure / 5xx / timeouts** | Each API call is retried with exponential backoff + jitter. If it still fails, the video is re-queued with a persistent, doubling delay (5 min → 10 → 20 …, capped at 6 h) up to `MAX_ATTEMPTS`, then marked `failed`. |
| **Interrupted upload** | The upload resumes from the byte offset Instagram reports instead of starting over. |
| **Invalid file** (not `.mp4`, empty, too large, no `ftyp` header, rejected by Instagram) | Non-`.mp4` files are ignored; unusable `.mp4`s are marked `invalid` with the reason and are not retried. |
| **Duplicate upload** | Five independent guards, including two that live in Drive itself. See [How it avoids reposting](#how-it-avoids-reposting-the-same-videos). |
| **Expired/invalid token or missing permission** | `CRITICAL` log, pauses 15 minutes at a time, nothing is lost. |
| **Drive move fails after a successful post** | The post is **never** rolled back or repeated. The move is retried every cycle until it succeeds. |
| **Process killed mid-upload** | See below. |
| **Corrupt/missing `captions.csv`** | Last good version stays in use; error is logged. |

**Never double-post.** The Instagram container ID is written to SQLite *before* the upload starts. After a
crash, the next attempt inspects that container instead of starting over:

| Container state | Action |
|---|---|
| `PUBLISHED` | Already live: recover the media ID, do **not** post again |
| `FINISHED` | Processed but unpublished: publish it |
| `IN_PROGRESS` | Wait for processing (or start fresh if the upload was incomplete) |
| `ERROR` / `EXPIRED` | Discard and start with a fresh container |

The final `media_publish` call is deliberately **not** retried blindly on network/5xx errors, because the
request may have succeeded server-side. The next attempt checks the container state first. In the rare case
that a Reel is confirmed published but its media ID can't be recovered, the video is recorded as published
(with a note in `last_error`) rather than posted again.

---

## Logging

* **Console:** human-readable (`LOG_FORMAT=text`) or JSON (`LOG_FORMAT=json`).
* **File:** `logs/reels_bot.log`, always JSON (one object per line), rotated at `LOG_MAX_BYTES` with
  `LOG_BACKUP_COUNT` backups.
* **Structured fields** on every event, for example:

  ```json
  {"ts":"2026-11-17T15:00:04.123Z","level":"INFO","logger":"reels_bot.service","message":"video published","video_id":7,"file_name":"a.mp4","media_id":"1790...","uploaded_at":"2026-11-17T15:00:04Z"}
  ```
* The access token is passed in an HTTP header (never a URL) and any configured secret is scrubbed from
  every log line, including tracebacks.

---

## Tests

```bash
pip install -r requirements-dev.txt
python -m pytest
```

The suite covers caption parsing, config validation, retry/backoff, the SQLite layer, Instagram error
classification and the resumable-upload flow (including "publish is never blindly retried"), Drive client
behaviour, logging redaction, scheduling arithmetic (including DST), and the full orchestration loop:
happy path, duplicates, invalid files, rate limits, auth errors, crash recovery in every container state,
and restart persistence.

---

## Troubleshooting

| Symptom | Likely cause / fix |
|---|---|
| `Google service-account key not found` | Put the key at `credentials/service-account.json` or set `GOOGLE_SERVICE_ACCOUNT_FILE`. |
| `Drive folder … not found, or it is not shared with the service account` | Share the folder with the service-account e-mail as **Editor**; check the folder ID. |
| Files are posted but not moved | The service account only has Viewer access. Make it Editor. The move retries every cycle. |
| `Instagram API error … code=190` | Token expired or revoked. Generate a new long-lived token. |
| `code=10` / `code=200` | Missing permission (`instagram_content_publish`) or account is not a professional account. |
| Container creation/upload rejected as unavailable | The app may not have Facebook Login for Business implemented (see the prerequisite above). |
| Video stays `queued` | Check `status` and the log. Typical causes: `captions.csv` has no matching row; a retry back-off or rate-limit pause is active; scheduling mode is waiting for its slot. |
| Video marked `invalid` | Read `last_error` (`status` command). After fixing/re-encoding the file, drop it in again as a new file, or `retry-failed --include-invalid`. |
| `another reels-autoposter instance is already using …` | Only one instance per database. Stop the other one. |
| Permission denied writing `data/` or `logs/` in Docker | Create the folders yourself first, and set `PUID`/`PGID` to your user. |

---

## Known limitations

* **Not verified against live APIs.** Endpoints, parameters and error handling follow Meta's and Google's
  public documentation (Graph API `v26.0`) and are exercised by tests with fakes, not by real accounts.
* **No automatic token refresh.** Long-lived Instagram tokens last ~60 days; renew them before they expire.
* **Resumable upload only.** There is no `video_url` fallback (see the prerequisite note).
* **Reel options** such as cover image, collaborators, location and audio name are not exposed; only the
  caption and hashtags are sent.
* **One account per instance.** Run another container (with its own `.env` and database) per account.
* **Single process.** SQLite plus a file lock is plenty for this workload, but it is not designed for
  multiple concurrent workers.
