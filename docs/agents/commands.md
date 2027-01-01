# Commands

Read this for how to start, build and configure the server and frontend. How to run the tests, and what each one
covers, is in [`testing.md`](testing.md).

### Racket (from the repo root)
- `racket server.rkt`: start the WebSocket server on port 8081. Enter stops it; without a terminal it runs until it is
  killed.
- `racket server.rkt --port 9000`: another port.
- `racket server.rkt --timeout 60`: end a connection that has been silent for so many seconds. The WebSocket package's
  own limit is 300.
- `raco test game.rkt client.rkt storage.rkt names.rkt listener.rkt`: unit tests.
- `raco test rows-tests.rkt searches.rkt abandonments.rkt`: tests of the report scripts. They need `sqlite3`.
- `raco test -t tests.rkt` and `raco test -t server-tests.rkt`: integration tests, which start servers of their own.
- `racket searches.rkt` and `racket abandonments.rkt`: summaries of the rows that `rows.sh` prints (see `CLAUDE.md`).

### Server settings

Environment variables, all optional. A value that isn't a number counts as not set. The names have hyphens, which a
shell can't `export`, so start the server with `env NAME=value racket server.rkt`.

| Setting | Default | What it is |
|---|---|---|
| `GAME-DB` | `game.db` (not in git) | The SQLite file, `/data/game.db` in production. Matches it holds are put back at the start |
| `GAME-PORT` | 8081 | Where the bots connect. `--port` sets it |
| `MATCH-TARGET` | the table's own | Points that win a match, for every table. A table's own is 2 (Quick) or 6 (Classic). 0 ends a match after one hand |
| `RECONNECT-GRACE` | 45 | Seconds a player who dropped out of a match has to come back |
| `SOLO-PAUSE-SECONDS` | 21600 (6 hours) | How long a match against bots alone stays paused after that. 0 closes it instead |
| `LOBBY-HOLD-SECONDS` | 300 | How long a waiting table keeps the seat of a player who dropped |
| `BID-SECONDS` | 45 | Time to bid. Then the server passes, or opens at 16 for the opener |
| `TRUMP-SECONDS` | 45 | Time to choose the trump. Then the server takes the longest suit |
| `TURN-SECONDS` | 30 | Time to play a card. Then the server plays a random legal one |
| `NEXT-HAND-SECONDS` | 60 | Time for the host to deal the next hand. Then it deals itself |
| `SEARCH-WAIT-ALONE` | 5 | Play online: the first searcher's wait for others |
| `SEARCH-WAIT-RECENT` | 10 | The same, when somebody else searched lately |
| `SEARCH-RECENT-WINDOW` | 300 | How many seconds back "lately" goes |
| `SEARCH-WAIT-JOINED` | 15 | At least this long from the moment another player joins |
| `SEARCH-WAIT-CAP` | 30 | Never longer than this from the first searcher's start |
| `MIN-CLIENT-PROTOCOL` | 1 | Apps whose `client-hello` gives a lower version are told to update. See `architecture-backend.md` before raising it |
| `REMINDERS-PORT` | none | Where `notify.sh` reaches the server. It has no password: keep it off the internet |
| `INVITE-SECONDS` | 45 | How long an invite to a table waits for its answer |
| `INVITE-AGAIN-SECONDS` | 60 | How long before the same player can be invited again |
| `INVITE-DECLINED-SECONDS` | 600 | The same, after they said no |
| `FCM_SERVICE_ACCOUNT` | none | The text of Firebase's service account key. Without it, no notifications go out. See `docs/deployment.md` |
| `OPS_METRICS_TOKEN` | none | The password for `ops-metrics`. Without one, nobody gets the figures |

Except for `GAME-DB`, they are read each time they are used, so a test can change them while a server runs in the same
process.

### Frontend (from `app/`)
- `npm run dev`: Vite's development server, on port 5173. `?port=9000` in the address picks the game server.
- `npm run build`: check the types and build the site into `dist/`.
- `npm run preview`: serve that build on port 4173.
- `npm test`: unit tests (vitest).
- `node scripts/bake-atlas.mjs`, `bake-og.mjs` and `bake-store.mjs` make the Android card atlas, the link previews and
  the Play Store pictures. Their headers say how.

| Build setting | What it is |
|---|---|
| `VITE_SERVER_URL` | The game server. `netlify.toml` sets production's. Without it, `ws://localhost:8081/test` |
| `VITE_SENTRY_DSN` | Send error reports somewhere other than production's Sentry project |
| `SENTRY_AUTH_TOKEN` | Upload the source maps to Sentry, and leave them out of `dist/` |
| `COMMIT_REF` | The commit that names the release in error reports. Netlify sets it; otherwise it comes from git |

Android's commands are in [`../../android/README.md`](../../android/README.md).
