# Game server image for fly.io (or any container host).
# State lives in memory with SQLite persistence on /data — run exactly
# one instance, with a volume mounted at /data (see fly.toml).
FROM racket/racket:8.11-full

WORKDIR /app

# dependencies first so source edits don't bust this layer
# --no-docs: scribble doc indexing fails in the slim image and isn't needed
# rfc6455 is pinned: listener.rkt uses modules inside it. Change it here and in ci.yml together.
ARG rfc6455=e3a87e914e25841a6e1bb996aa001aeb178284bf
# The catalog is named because this image asks the pre-built one first, whose checksums are of zip files, not commits.
RUN raco pkg install --auto --batch --no-docs --catalog https://pkgs.racket-lang.org --checksum $rfc6455 rfc6455
# sqlite backs match persistence and the leaderboard; its command line reads
# the reports (rows.sh). openssl signs in to send notifications (push.rkt). curl
# asks after the server's health (keep-running.sh)
RUN apt-get update \
    && apt-get install -y --no-install-recommends libsqlite3-0 sqlite3 openssl ca-certificates curl \
    && rm -rf /var/lib/apt/lists/*

COPY game.rkt client.rkt server.rkt listener.rkt names.rkt push.rkt reminders.rkt storage.rkt rows.sh keep-running.sh ./
RUN raco make server.rkt

EXPOSE 8080

# it starts the server again when that has frozen. Not with sh, which would drop GAME-DB
CMD ["bash", "keep-running.sh", "racket", "server.rkt", "--port", "8080"]
