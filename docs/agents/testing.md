# Testing

Read this before running tests, or writing or changing a test.

Four layers; run all of them after non-trivial changes. CI
(`.github/workflows/ci.yml`) runs every layer — including the browser
suites, headless — on each push.

1. **Racket unit** — `raco test game.rkt` (dealing, bidding, trick
   resolution incl. trump-exposure timing, scoring), `raco test client.rkt`
   (bot bidding/trump/play heuristics), and `raco test storage.rkt`
   (persistence rows, history, leaderboard, search log), `raco test names.rkt`
   (what players may call themselves), plus the report
   scripts, `raco test rows-tests.rkt searches.rkt abandonments.rkt` (these need
   the `sqlite3` command), and
   `raco test listener.rkt` (limits on what a connection may send).
2. **Frontend unit** — `cd app && npm test` (vitest: sexpr/protocol codecs,
   game model reducer and play-legality rules).
3. **Server integration** — `raco test -t tests.rkt` (boots a server on port
   18081, or `TEST-PORT`, so it never collides with a dev server). Set that with
   `env TEST-PORT=… racket -l- raco test -t tests.rkt`: shells, and the `raco`
   script, drop a variable with a hyphen in its name.
   Play online scenarios set short search waits through the `SEARCH-WAIT-*`
   env vars. `raco test -t server-tests.rkt` runs the same way, and covers the
   server itself: limits, starting again with matches in the database, the
   health check and the logs.
   To choose the port, start Racket directly:
   `env TEST-PORT=18090 racket -l- raco test -t tests.rkt`. `raco` is a shell
   script on Linux, and the shell drops a variable with a `-` in its name.
4. **Browser end-to-end** — Playwright scripts under `app/scripts/`, run from
   `app/` with both servers up (`racket server.rkt --port 8082` and
   `npm run dev -- --port 5179`; pass the page URL as the argument).
   **Run these headed (`HEADED=1`) by default** — a visible browser window —
   so layout/positioning problems are actually seen; drop the flag only in
   CI or sandboxes without a display:

   ```sh
   HEADED=1 node scripts/play-game.mjs           "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/play-multiplayer.mjs    "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-match.mjs          "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-reconnect.mjs      "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-connection.mjs     "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-names.mjs          "http://localhost:5179/?port=8085"  # RECONNECT-GRACE=4 MATCH-TARGET=0 SEARCH-WAIT-ALONE=20
   HEADED=1 node scripts/test-keyboard.mjs       "http://localhost:5179/?port=8086"  # RECONNECT-GRACE=4
   HEADED=1 node scripts/test-lobby-controls.mjs "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-multi-tables.mjs   "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-play-online.mjs    "http://localhost:5179/?port=8082"  # server with SEARCH-WAIT-ALONE=20
   HEADED=1 node scripts/test-mobile.mjs         "http://localhost:5179/?port=8082"
   HEADED=1 node scripts/test-prompt-clearance.mjs "http://localhost:5179/?port=8082"  # CI: a few sizes
   HEADED=1 node scripts/test-text-clearance.mjs "http://localhost:5179/?port=8082"  # local only
   HEADED=1 node scripts/test-domain-move.mjs    http://localhost:4173  # after npm run build && npx vite preview --port 4173
   HEADED=1 node scripts/test-security-headers.mjs 8082 4180  # after VITE_SERVER_URL=wss://twenty-eight-game.fly.dev/test npm run build
   HEADED=1 node scripts/test-restart.mjs        "http://localhost:5179/?port=8083"  # starts its own server: nothing on 8083
   HEADED=1 node scripts/test-turn-timer.mjs     "http://localhost:5179/?port=8084"  # server with TURN-SECONDS=15
   HEADED=1 node scripts/test-layout-matrix.mjs  "http://localhost:5179/?port=8082" "http://localhost:5179/?port=8083"  # local only
   ```

   - `play-game.mjs` — one human + 3 bots: lobby → bid → trump → all 8 tricks
     → the between-hands result; first plays use real drag/click gestures.
   - `play-multiplayer.mjs` — two browser pages play one table through the
     first hand; an emote bubble crosses the table on the way.
   - `test-match.mjs` — host + guest + 2 bots play a two-hand match: the
     between-hands panel (host deal button vs guest waiting note), match
     scores mirroring, dealer rotation, then the guest leaves (two-step
     confirm) — the host gets the abandon panel, replaces the seat with a
     bot, plays hand 3 against it, and the last human's leave closes the
     match.
   - `test-reconnect.mjs` — mid-hand page reload: localStorage identity
     auto-rejoins the seat, the snapshot restores hand/trick/scores/labels;
     then a mid-hand socket drop (backgrounded phone) shows the reconnecting
     holding screen — never the start screen's create/join — and auto-rejoins
     before the hand plays out; leaving clears the stored match.
   - `test-connection.mjs` — a bad network (hung up, silent, slow, through a
     proxy of its own), two tabs, a refused card, an error in the page and no
     3D graphics. `ONLY=` picks checks and `SIZE=390x844` a window; a second
     URL, of a server with short limits (named at the top of the script), adds
     the vote and the countdowns.
   - `test-names.mjs` — four people with names in Malayalam, Hindi, emoji,
     HTML and 20 wide letters: every screen that names a player, a rename in
     the match, and names that fit. `SIZE=360x800` for a phone.
   - `test-keyboard.mjs` — a whole match without the mouse: where the focus is
     at each step, the accessibility tree of the hand, dialogs and Escape,
     placing cards by hand, and what the live regions say, in order and at a
     pace. `SIZE=390x844` for a phone, `MOTION=reduce` for reduced motion. It
     reads Chrome's accessibility tree; it is not a real screen reader.
   - `test-lobby-controls.mjs` — standings panel, invite links (the seats
     left under the join button; a closed or unknown table's link saying why
     with no join offered; an invite that goes stale while open recovering to
     the start screen with the reason), kick bot/human, leave, close table, and
     a disconnected host's table waiting for them. `HOLD=10`, with the server at
     `LOBBY-HOLD-SECONDS=10`, also checks that it closes after that.
   - `test-multi-tables.mjs` — two concurrent tables; the guest joins table B
     by its invite link (there is no room browser any more).
   - `test-play-online.mjs` — two pages search together and become partners
     (seats 0 and 2) with two bots; when one leaves, a bot takes the seat with
     no vote; a lone phone-sized page cancels, searches again and presses
     Play with bots now. Start the server with `SEARCH-WAIT-ALONE=20` so the
     two pages meet.
   - `test-layout-matrix.mjs` and the full `test-prompt-clearance.mjs` hold a
     bid, the trump or a card for minutes, past the server's time limits. Start
     their servers with `BID-SECONDS`, `TRUMP-SECONDS`, `TURN-SECONDS` and
     `NEXT-HAND-SECONDS` at `3600`.
   - `test-arrange.mjs` — LOCAL ONLY: sorting and placing the hand's cards, with
     every card in view beside the panel at six sizes.
   - `test-android-match.mjs` — LOCAL ONLY: a match between the Android app on
     an emulator and a page. Its header says how to start it.
   - `test-responsive-layout.mjs` — LOCAL ONLY: one frozen table at wide,
     short, compact and phone sizes.
   - `test-mobile.mjs` — phone viewport (390×844, touch emulation): panels and
     hand must fit the screen, full hand played with real taps.
   - `test-prompt-clearance.mjs` — holds a real match on the bid and trump
     prompts and sweeps the window across about 480 sizes, in-between shapes
     and media-query edges included: a prompt may not touch the hand, a seat,
     its bid or the HUD. The bid panel is measured opening the bidding, with a
     bid to beat, and with two numbers left. The full grid takes 12 minutes or
     more, so CI passes `SIZES=` for a few of them.
   - `test-domain-move.mjs` — serves both names, respawnfi.com and
     28.corrodedlabs.com, from a local build: an old visitor's saved settings
     reach the new name on the way in, and don't overwrite settings already
     there. A hand-over link from anywhere else saves nothing. No game server
     needed.
   - `test-security-headers.mjs` — LOCAL ONLY: serves the build under its real
     names with the headers from `netlify.toml`, all of it on this computer,
     and plays a hand: the browser may report nothing blocked, on the game's
     page or any other.
   - `test-text-clearance.mjs` — LOCAL ONLY (about 6 minutes): plays real bot
     hands at phone sizes (real mobile emulation) and a few desktop ones, and
     every 80 ms checks that no text lies on a card (still, in flight, being
     collected, or the hand's shadow) or on other text, and that the page never
     scrolls sideways. The start, friends, search and lobby screens, the menu
     and the result are checked too. One screenshot per distinct case goes to
     `OUT=` (default under `/tmp`). `SIZES=`, `HANDS=`, `PARALLEL=` narrow or
     widen the run; `MOMENTS=1` also shoots each kind of moment once per size.
   - `test-restart.mjs` — proves a match survives a restart: the page
     auto-rejoins the restored match with its score carried. It starts and
     kills a game server of its own, on the port in the URL and a new
     database.
   - `test-turn-timer.mjs` — a player lets a turn run out: the clock counts
     down, the server plays for them and the hand goes on.
   - `test-layout-matrix.mjs` — LOCAL ONLY (not in CI: it takes about 20
     minutes): every screen at 23 window sizes against a real server, measured
     for overlaps, cut-offs and small targets, with stale status lines too. The
     second URL is a `MATCH-TARGET=0` server, for the match-over panel. `SIZES=`
     and `ONLY=` narrow a run.
   - All scripts honour `HEADED=1`. Screenshots land in `/tmp/game-shots*`;
     scripts exit non-zero on console errors. Any new test script must follow
     the same pattern (`headless: !process.env.HEADED`).
   - Inspect the screenshots after a run — they're the positioning record
     (hand fan, trick cross, seat name labels, overlays).

### Multi-user testing pattern

Simulate N users by opening N pages from one `chromium` instance — each page
is an independent user (own websocket, own identity):

```js
const page = await browser.newPage();
await page.goto(url);
await page.fill("#player-name", "Asha");
await page.click("#friends-button");       // or #play-online for the search
await page.click("#create-button");        // guests open the host's invite link
```

Drive decisions through the `window.__game` debug bridge instead of 3D
gestures: `state()` (the reducer model — poll it with `waitForFunction`),
`legalCards()`, `play(id)`, `bid(n)`, `pass()`, `trump(suit)`, `expose()`,
`nextHand()`, `addBot()`, `startGame()`, `leaveTable()`, `leaveMatch()`,
`resolveAbandon('replace'|'close')`, `kick(member)`, `roomName()`,
`cardStates()` (dimming), `emote(id)`, `inviteLink()`,
`joinByLink(name, room)`, `standings(name)`, `dropSocket()` (sever the
websocket as a backgrounded phone would; tests the reconnect screen).
Launch with `channel: "chrome"` locally (`/usr/bin/chromium` in CI sandboxes)
and `--enable-unsafe-swiftshader --use-angle=swiftshader` for headless WebGL.
