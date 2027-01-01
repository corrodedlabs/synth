# Deployment — Netlify (frontend) + fly.io (backend)

**Live now:** https://28.corrodedlabs.com (frontend, Netlify site
`twenty-eight-game`; respawnfi.com, its old name, and https://twenty-eight-game.netlify.app redirect to it) ·
`wss://twenty-eight-game.fly.dev/test` (backend, fly app `twenty-eight-game`,
region sin).

## Auto-deploy

Every push to `master` that passes CI deploys itself
(`.github/workflows/deploy.yml`): backend first, then a WebSocket check and a health check, then
the frontend. If the backend or its check fails, the frontend is not deployed.
Re-run a deploy of `master` from the Actions tab ("Deploy" → "Run workflow"),
which skips the CI gate.

It needs two repository secrets:

```sh
# Fly deploy token, limited to this app; expires after a year, then repeat this
fly tokens create deploy -a twenty-eight-game -n github-actions-deploy -x 8760h \
  | gh secret set FLY_API_TOKEN -R corrodedlabs/synth

# Netlify personal access token, created in the Netlify dashboard (user settings)
gh secret set NETLIFY_AUTH_TOKEN -R corrodedlabs/synth
```

To deploy by hand, from the repo root: `fly deploy --remote-only --ha=false` for
the server. For the website, run the Build and Deploy steps of `deploy.yml`:
`netlify deploy --build --prod` alone leaves out the edge functions (invite
previews and the old name's redirects).

```
Browser ── https ──▶ Netlify (static Vite build, app/dist)
   │
   └── wss://<app>.fly.dev/test ──▶ fly.io (Racket server, 1 machine)
```

### What a deploy loses

- **Matches survive.** A match in play goes on from the start of its hand, with the score kept. Its players have
  `RECONNECT-GRACE` seconds from the new start to come back, which the website and the app do by themselves. Paused
  matches stay paused.
- **Waiting tables and searches are lost.** They live in memory only: guests and hosts have to open a table or search
  again, and an old invite link says its table isn't there.
- Clients have to connect again, so pick a quiet time.

### Rolling back

Redeploying an old version doesn't change `master`, so the next push deploys the bad one again. Revert the commit on
`master` too.

**The server.** Find the release before in the list, and deploy its image from the repo root:

```sh
fly releases -a twenty-eight-game --image
fly deploy -a twenty-eight-game --ha=false --image registry.fly.io/twenty-eight-game:deployment-<id>
```

The database stays as it is. Changes to it only add columns and tables, so the server before runs on it; keep it that
way.

**The website.** In the Netlify dashboard, open the site's Deploys, pick the last good one (each is named after its
commit) and press Publish deploy. It's live at once, without a build.

The website and the server are never swapped at the same moment, so each has to work with the other's previous version.

### Backups

fly.io takes a snapshot of the volume every day and keeps five days of them:

```sh
fly volumes list -a twenty-eight-game
fly volumes snapshots list <volume id>
fly volumes snapshots create <volume id>          # one more, before a risky deploy
fly volumes create data -a twenty-eight-game --region sin --size 1 --snapshot-id <snapshot id>   # a new volume from one
```

The server uses the new volume once its machine is moved to it: see [fly's guide](https://docs.fly.io/volumes/snapshots).
Putting an old snapshot back loses everything since: standings, names, and the keys of new players. Going back to an
older server doesn't need it.

## Backend → fly.io

The server is containerised by the root `Dockerfile` and configured by
`fly.toml`. fly terminates TLS, so the browser speaks `wss://` while the
server itself only knows plain WebSockets on port 8080.

```sh
fly auth login
fly launch --no-deploy     # creates the app; accept the existing fly.toml
fly deploy
```

Notes:

- **Exactly one machine.** Hot state (users, rooms, running games) is in
  process memory. `fly.toml` pins `min_machines_running = 1` and
  `auto_stop_machines = "off"`; do not `fly scale count 2`.
- **SQLite on a volume.** Running matches and match history persist to
  `GAME-DB` (`/data/game.db` in prod — `[env]` + `[mounts]` in `fly.toml`).
  One-time setup: `fly volumes create data --size 1 --region sin`. On boot
  the server restores every interrupted match: human seats wait inside the
  reconnect grace (their browsers auto-rejoin; the interrupted hand is
  re-dealt with the match score carried) and bot seats get fresh bots, so
  deploys and crashes no longer kill games. Players who connect while this
  goes on wait for it, 15 seconds at most. A restored match nobody
  comes back to ends when the grace runs out, or is paused if it was one player
  against bots. The same database feeds
  the start screen's standings panel (humans only, keyed on the stable
  browser id so renames keep history).
- The app name in `fly.toml` (`twenty-eight-game`) must be globally unique on
  fly — change it if taken, and update `VITE_SERVER_URL` to match.
- Verify after deploy: `fly logs` should show `port is 8080`, and
  `wss://<app>.fly.dev/test` should accept a WebSocket connection.
  `https://<app>.fly.dev/health` answers `ok` once a table can be made, and
  503 with the reason when it can't. fly.io asks it every minute (`[checks]` in
  `fly.toml`): `fly checks list -a <app>`.
- **A frozen server is started again by itself**, after about 3 to 4 minutes. `keep-running.sh` starts the server and
  asks `/health` every 30 seconds. A new server has 3 minutes for its first answer; after that, five times in a row without one, or without a table, and it logs what the
  server was doing and replaces it. Matches come back as after a deploy. To see whether it happened, and the evidence:
  `fly logs -a <app> --no-tail | grep keep-running`. That shows recent logs only. By hand:
  `fly machine restart <machine id> -a <app>`.
  It was made after the freeze of 1 January 2027 (03:10 to 05:21 UTC), whose cause isn't known: the process slept, its
  timers still ran, and 156 connections waited at the door without being let in. Memory and disk were fine.
- The in-process bots dial back into the server via `GAME-PORT`, which the
  `--port` flag sets automatically — nothing to configure.
- Clients ping when a connection has been quiet for 25 s (the website for 10 s in a match), so fly's proxy will not cull
  quiet lobby sockets.

## Frontend → Netlify

`netlify.toml` does everything: base `app/`, build `npm run build`, publish
`app/dist`, and bakes `VITE_SERVER_URL` into the bundle at build time.

`deploy.yml` builds and deploys it with the Netlify CLI, and moves the edge
functions to where the CLI looks for them. To set up another site, link it once
with `netlify init`.

If your fly app name differs from `twenty-eight-game`, set
`VITE_SERVER_URL=wss://<your-app>.fly.dev/test` — in `netlify.toml` or as a
site environment variable (UI value wins over the toml at build time only if
you remove it from the toml; prefer keeping one source).

### Error reports (Sentry)

- `app/src/sentry.ts` reports to the `twenty-eight-web` project in Sentry's EU region. `VITE_SENTRY_DSN` at build
  time sends the reports somewhere else, such as a fake Sentry on this computer. The development server reports
  nothing unless it's set.
- Each release is named `twenty-eight-web@<commit>`, from Netlify's `COMMIT_REF` or the checkout
  (`app/vite.config.ts`). With `SENTRY_AUTH_TOKEN` set, the build also uploads its source maps under that name and
  leaves them out of the site. `deploy.yml` doesn't set it, so production's error reports show minified code.
- Nothing about a player may be sent: `app/src/sentryScrub.ts` takes it out, and the privacy policy
  (`app/public/privacy/index.html`) says so. Change the two together.

### Invite notifications (Firebase)

Off until both halves are in place. Only the project's owner can do these:

1. In the [Firebase console](https://console.firebase.google.com), make a project (Analytics isn't needed) and add an
   Android app with the package name `com.respawnfi.twentyeight`.
2. Download its `google-services.json` to `android/app/`. A build without it works, and offers no notifications. The
   file holds no secret, but restrict its API key to the app in the Google Cloud console.
3. In the project's settings, under Service accounts, make a new private key. The file is a secret: never commit it.
4. Give it to the server. This restarts it:
   `fly secrets set FCM_SERVICE_ACCOUNT="$(cat the-key-file.json)" -a twenty-eight-game`, then delete the file.
5. Before the release goes out, update the Play Console's Data safety form: other players see the name and activity, and
   a device ID (the token) goes to the game's server and Google for the app's own working.

**Reminders** to many players at once go through `./notify.sh`, which explains itself. It reaches the server over fly's
private network (`fly proxy`), on the port in `REMINDERS-PORT`. That port has no password, so never list it as a service
in `fly.toml`. The Sunday one is off until `./notify.sh --weekend on`.

To switch all notifications off for everyone, unset the secret. Problems show in the server's log as `notification not sent: …`,
never with whose it was.

### Link previews

- **Images:** `app/public/og.jpg` (any link) and `app/public/og-invite.jpg`
  (an invite link). WhatsApp often shows only a square thumbnail cut from the
  middle, so everything that matters sits in the central 630×630 of the
  1200×630 image. Both are baked by `app/scripts/bake-og.mjs` from the client's
  fonts and the app's icon: run `node scripts/bake-og.mjs` from `app/`, with no
  server needed.
  Keep them well under 300 KB, or WhatsApp drops them.
- **Invite text:** the edge function `app/netlify/edge-functions/invite-preview.ts`
  runs on `/`. With a `join` param it rewrites the page's og: and twitter:
  tags to name the table and use `og-invite.jpg`. Every other request passes
  through untouched, and on any error the page goes out as it was. The rewrite
  itself is `app/netlify/lib/invite-preview.ts`, tested by vitest.
- **Checking the bundle without deploying:** `npx netlify-cli@21.2.1 build --offline`
  from the repo root builds the site and packages the edge function into
  `app/.netlify/edge-functions-dist`.
- **WhatsApp caches previews** per URL, so a link that was already shared keeps
  its old preview. Test with a fresh room name.

### Security headers

`netlify.toml` sends a content security policy and friends with every page. It names everything the site loads
or talks to, so these need a matching change there:

- a new game server address: `VITE_SERVER_URL` and `connect-src`;
- another crash reporter or beacon address, also when it's set in the Netlify UI: `connect-src`;
- an edited inline `<script>` in any page: its sha256 in `script-src` (`npm test` prints the new value).

`app/scripts/test-security-headers.mjs` serves a local build under its real names with these headers and plays
a hand. A blocked request shows in the browser's console as a policy violation.

### Domains

- **28.corrodedlabs.com** is the game's name. Its DNS is in Cloudflare (zone `corrodedlabs.com`): a CNAME
  `28` → `twenty-eight-game.netlify.app`, **DNS only** (grey cloud), so Netlify issues and renews the
  certificate. Proxying it through Cloudflare would break that. Other games get their own subdomain the
  same way; `corrodedlabs.com` itself is meant to become the studio's hub, linking to them.
- **respawnfi.com**, the old name, stays on the same Netlify site as a domain alias. Its DNS is at GoDaddy.
  Keep it registered, and pointing here, for at least two years: old invite links, link previews and the
  0.1 Android app all use it.
- **What the old name does** is the edge function `app/netlify/edge-functions/domain-move.ts` (rules in
  `app/netlify/lib/domain-move.ts`, tested by vitest):
  - every page, `/` included, gets a 301 to the same path and query on the new name;
  - a copy of `/` that still runs on the old name (the first script in `index.html`) hands the player's
    `game28-` settings (name, seat id, an unfinished match) to the new name after `#`, which never reaches a
    server, and goes there. The new name takes each one only when it has none of its own, and only when the
    browser says the visit came from the old name (`document.referrer`). A browser that hides where it came
    from hands nothing over. `app/scripts/test-domain-move.mjs` checks that against a local build;
  - `/.well-known/` keeps answering on the old name, because Android checks `assetlinks.json` there without
    following redirects. While the old name serves it, 0.1 phones keep opening old invite links in the app.
- **Retiring the hand-over:** `/` on the old name already gets the 301, so new visits never run the script.
  It can be removed from `index.html`, with its check and its sha256 in `netlify.toml`.
- **Search Console:** the new name has its own property and sitemap; respawnfi.com's property has had a
  Change of Address to it.

## Server URL resolution (client)

`app/src/net/serverUrl.ts` decides. A built site (`npm run build`, so every
Netlify deploy) talks only to `VITE_SERVER_URL`, or `ws://localhost:8081/test`
if it was built without one. Links can't change that: the page sends the
player's id and secret key to its server, so a link that chose the server could
take over the player's seat.

The development server (`npm run dev`, used by every browser test) also
accepts, most specific first:

1. `?server=ws://host:port/path`
2. `?port=9000` → `ws://localhost:9000/test`
3. `VITE_SERVER_URL`
4. `ws://localhost:8081/test`

To try a built site against another server, build it with that
`VITE_SERVER_URL`, as in the rehearsal below.

## Local production rehearsal

```sh
docker build -t game-28 . && docker run -p 8080:8080 game-28
cd app && VITE_SERVER_URL=ws://localhost:8080/test npm run build && npm run preview
```

## Production behaviours to know

- A player whose connection drops while waiting at a table keeps the seat for
  `LOBBY-HOLD-SECONDS` (300). After that a guest is removed, and a host's table closes.
- Bots are released (connections closed) when a game ends, when they are
  kicked, or when their table closes.
- There is no login: a player is an email the app generates, plus a random key it makes on the device.
  The server keeps a hash of the key and refuses anyone else who sends that id, and it shows an email only
  to its owner (`docs/agents/architecture-backend.md`, "Who sees whose email"). Android apps from before
  keys send none, so their players are recognised by id alone. Do not store anything sensitive.
- Mid-game reconnection: a refreshed or briefly dropped player has
  `RECONNECT-GRACE` seconds (default 45) to come back. Their identity lives
  in localStorage, so the reloaded page auto-rejoins: the server rebinds the
  seat's socket and replies to `(rejoin <email>)` with a live snapshot
  (hand, trick, scores, whose turn, pending request). Everyone else sees
  "X lost connection… / X is back" in the status line and play simply
  resumes. The server notices a dead socket within ~1s (every wait watches
  all four seats).
- When the grace runs out, or a player leaves on purpose: in Play online a bot
  takes the seat at once. At a friends' table the others are told
  (`seat-abandoned`) and choose: a bot in the seat (`replace-with-bot`; it gets
  the seat's hand, and the next human deals if the host left), or the end of
  the match (`close-game` → `game-aborted`). When the last human leaves, the
  match closes.
- A player alone with bots who drops out has the match paused for 6 hours
  (`SOLO-PAUSE-SECONDS`), also over a restart, and picks it up by coming back.
- The Android app's diagnostics reports are kept for 30 days in the `reports`
  table of `/data/game.db`. Read the newest with
  `fly ssh console -a twenty-eight-game -C "sh /app/rows.sh reports 20"`.
  Don't start Racket on the machine to look at the database: `rows.sh` uses
  `sqlite3`, which takes 5 MB where a second Racket takes 130.

## Deleting a player's data

The privacy policy promises this on request. A player is the random part of their id: `k3x9ab` in
`asha-k3x9ab@game.local`. Make sure the request comes from that player, and that they aren't in a match.
Then run this on `/data/game.db` with `sqlite3` (not `-readonly`), with their id in the first line:

```sql
.parameter set :id "'k3x9ab'"
PRAGMA busy_timeout = 5000;
BEGIN IMMEDIATE;
DELETE FROM standings_events WHERE player_id = :id;
DELETE FROM standings_totals WHERE player_id = :id;
DELETE FROM player_names WHERE player_id = :id;
DELETE FROM player_keys WHERE player_id = :id;
DELETE FROM sessions_daily WHERE player_id = :id;
DELETE FROM players WHERE id = :id;
DELETE FROM directory WHERE player_id = :id;
DELETE FROM played_together WHERE :id IN (player_id, other_id);
DELETE FROM blocks WHERE :id IN (player_id, blocked_id);
DELETE FROM left_invites WHERE :id IN (from_id, to_id);
DELETE FROM push_tokens WHERE player_id = :id;
DELETE FROM matches WHERE instr(members, '-' || :id || '@game.local') > 0;
DELETE FROM live_matches WHERE instr(snapshot, '-' || :id || '@game.local') > 0;
COMMIT;
```

The standings of the others in those matches stay as they are.
