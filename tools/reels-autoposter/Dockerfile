# syntax=docker/dockerfile:1
FROM python:3.12-slim

ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1 \
    PIP_NO_CACHE_DIR=1 \
    PIP_DISABLE_PIP_VERSION_CHECK=1

WORKDIR /app

COPY requirements.txt .
RUN pip install -r requirements.txt

COPY reels_bot ./reels_bot

# Run as an unprivileged user. /app/data and /app/logs are mounted volumes.
RUN useradd --create-home --uid 1000 reels \
    && mkdir -p /app/data /app/logs /app/credentials \
    && chown -R reels:reels /app
USER reels

# Healthy if the service finished a cycle recently (see `health` command).
HEALTHCHECK --interval=5m --timeout=15s --start-period=2m --retries=3 \
    CMD ["python", "-m", "reels_bot", "health"]

ENTRYPOINT ["python", "-m", "reels_bot"]
CMD ["run"]
