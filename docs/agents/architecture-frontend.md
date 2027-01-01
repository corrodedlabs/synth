# Frontend architecture

Read this before changing anything under `app/`.

### Frontend (TypeScript/Three.js)

Server events drive a pure reducer; rendering reacts to dispatched actions. The server decides everything. The client
holds copies of some rules, only to show things before or without asking; whatever it sends, the server checks again.
**A change to one of these rules in the server needs the same change here** (and in Android's `core`):

| Copy | What it's for | The rule itself |
|---|---|---|
| `isLegalPlay`, `unplayableReason`, `canExposeTrump` (`GameModel.ts`) | dimming, why a card can't be played, the Reveal trump button. A card this calls illegal isn't sent, so a wrong copy blocks a legal card | `play-game` in `game.rkt` |
| `actingHostEmail` (`GameModel.ts`) | who gets the deal button | `acting-host` in `server.rkt` |
| `isMatchDecided`, `matchWinBonus`, `matchPointsEarned` (`HudModel.ts`) | the words and points of a result | `match-winner` in `game.rkt`, the points in `storage.rkt` |
| `MAX_BID`, `stakesWords` (`UiOverlay.ts`) | the numbers to bid, and what one is worth | `+max-bid+`, `hand-game-points` in `game.rkt` |
| `cardPoints` (`protocol.ts`), and the last trick's winner worked out from the points (`GameSession.ts`) | the running points, and where the last trick goes | `card-points` in `game.rkt` |


- `app/src/net/` — `sexpr.ts` (s-expression codec), `protocol.ts` (typed
  `ServerEvent`/`ClientCommand` ↔ s-expr), `SocketService.ts` (Effect-based
  WebSocket client exposing an event `Queue`), `playerKey.ts` (the secret that
  proves the player ID is ours), `serverUrl.ts` (which game server to use)
- `app/src/game/` — `GameModel.ts` (reducer + model; phase `idle` wipes the
  model so a dead session leaves no stale hand behind), `GameSession.ts`
  (Effect program: lobby ops, event loop, seat translation, heartbeat;
  identity persists in localStorage. A request made before the server has
  answered `connect-user` waits for that, and the last one wins. A dropped
  socket retries its way back to the match or the friends' table — behind the
  holding screen, not the start screen — until it's back or the table is
  gone. A quiet connection is pinged, and at once when the page is looked at
  again or the network returns; no answer in 4 to 5 s counts as a drop),
  `seatMemory.ts` (what localStorage keeps for that: the friends' table we
  wait at, a match left while offline, for which `leave-game` goes first on
  the next connection, and which tab is playing),
  `GameState.ts` (dispatch → Three.js/DOM rendering), `Card.ts` (unlit, so its
  colours are the art's own, with dimming as a tint)/`CardShape.ts` (its size
  and rounded corners, the same as Android's)/`Hand.ts`/
  `PlayArea.ts` (scene objects), `MockGameProgram.ts` (`?mock=1` offline mode),
  `TableLayout.ts` (where seats, cards and hand go at each window size; Android's
  copy is `table_layout` in `native/src/table.c`), `CardArrangement.ts` (the
  order the player keeps the hand in, which the model never sees),
  `GamePacing.ts` (every delay and duration, by speed and Reduce motion)
- `app/src/interaction/DragControls.ts` — mouse and touch on the cards: hover,
  tap, drag to play, drag to arrange
- `app/src/scene/SceneManager.ts` — draws a frame only when `DrawnState` sees
  the scene or camera differ from the last one, so nothing has to ask for a
  redraw. If a new material or light property should show, add it to
  `DrawnState.ts`. `Lighting.ts` holds the one light, which only casts shadows,
  and `Table.ts` the unseen plane they fall on
- `app/src/ui/UiOverlay.ts` — DOM overlay: start screen (Play online and
  Play with friends; the friends step holds the Quick/Classic choice; incl.
  the `?join=` invite-link entry and the standings panel), the Play online
  search screen (`#search-panel`, driven only by the server's
  `search-status` pushes: seats found, seconds left, play-bots-now, cancel),
  lobby (share-invite button), bid/trump panels, the
  abandon (replace-with-bot) panel, the holding screens (`#reconnect-panel`:
  back to a match, back to a table, or still connecting), notices over the
  whole page (`#notice`: playing in another tab, no 3D graphics, an error that
  keeps coming back), emote strip + bubbles, help overlay
- `app/src/ui/PlayersScreen.ts` — who is here, and inviting them: the number on
  the start screen, the players screen (who plays with whom at our table, and a list
  of the others) and the box an invite arrives in. `GameState.watchFromHome` keeps a quiet
  connection on the start screen for a player with a saved name; it says nothing
  when it fails and doesn't take the seat from another tab. Android's copy of the
  decisions is `Players.kt` in `android/core`
- `app/src/ui/HudModel.ts` — the score, results and lobby seats as plain data,
  without the page; `ScoreHud.ts` draws the score, the bid and the trump from it
- `app/src/ui/GameFeel.ts` — the effects over the table: seals, ink, the trump's
  reveal. The game never waits for one
- `app/src/utils/ZenCardTextures.ts` — cuts the card faces out of the sprite sheet
- `app/src/debug/DebugUI.ts` — sliders for light and shadow, loaded only with `?debug`
- `app/src/utils/Sound.ts` — synthesized Web Audio effects (card swishes,
  turn chimes, results) reacting to dispatched actions in `GameState`; mute
  toggle persisted in localStorage; `__game.sounds()` exposes attempt counters
- `app/src/main.ts` — bootstrapping plus the `window.__game` debug bridge
  used by the Playwright suites
- `app/src/telemetry.ts` — imported first by `main.ts`, loads Sentry (`sentry.ts`) once the page is idle. The
  first script in `index.html` keeps the errors before that (`window.__earlyErrors`), and `sentry.ts` reports
  them. Everything sent goes through `sentryScrub.ts`: no player ID, key, name or table name. Game messages
  are written to the console by the development server only
- An error while handling a server message is reported (`reportProblem.ts`)
  and the page reconnects, to rebuild the table from the server's snapshot;
  after 3 in 5 minutes it stops and says so (`GameState.startOver`). A card
  the server refuses is put back the same way, on the same connection
- `(session-replaced)` stops everything in this tab. Only "Play here" takes
  the seat back; two tabs must never reconnect against each other
- **Names:** `memberDisplayName`/`playerProfile` (`ui/PlayerProfile.ts`) are the
  only way from a member's email to a name. They read what `(player-names …)`
  has told this connection, or `(name-set …)` for our own, and only without
  that the email's letters.
  `GameSession` sends `(set-name …)` before every `connect-user` and on a
  rename (`rename()`, same connection and email, also in a match), and calls
  itself and its table by the `(name-set …)` answer. Count, cut and shorten
  names with `ui/nameText.ts`, never by `length` or `slice`; put them in the
  page with `textContent` only, and in a sentence through `inSentence`
- **Keyboard and screen readers:** the 3D table is a picture, so it is also
  there in words and buttons. `ui/HandButtons.ts` keeps a real, unseen button
  over each card (one Tab stop, arrow keys between cards); the pressed card goes
  through the same `tryPlayCard` as a click, and the focused one gets a red rim
  (`Hand.setFocused`). `ui/spoken.ts` holds every spoken word, as pure functions
  of the model: `newsOf` for what just happened, `tableWords` for what can be
  read at any time (`#table-words`). It must never name a trump the model
  doesn't have, and which cards can be played comes from `isLegalPlay` as for
  the dimming. `ui/Announcer.ts` says the news in `#spoken-log` at a readable
  pace, so don't put `aria-live` on anything else at the table.
  `ui/FocusKeeper.ts` moves the focus as panels come and go, only for someone
  at the keyboard: a new panel or dialog needs a line in its `PANELS`
- URL params: `?port=`/`?server=` (game server; development server only,
  see `net/serverUrl.ts`), `?join=<table>` (invite
  link), `?mock=1`, `?debug`
- Invite links: `GameState.prepareJoinLink` asks the server `(room-status …)`
  through `checkTable` (`GameSession.ts`) on a socket of its own. The join
  button says "Finding …" meanwhile; an open table gets its button and
  "N seats free" (`#join-note`); a full, playing, finished, closed or unknown
  one gets only the reason (`unavailableNote` in `HudModel.ts`) above the usual
  actions. No answer in 4 s offers the join as before. A join refused anyway
  (`joinRefused`) asks again and says why. Android says the same words.
- Link previews: `app/netlify/edge-functions/invite-preview.ts` gives `?join=`
  pages their own title and `og-invite.jpg`; see `docs/deployment.md`
- `app/src/game/DealerDeck.ts` — the dealer's face-down deck between hands:
  the last hand's two piles gather, two overhand shuffles there and back, a
  cut, then packets of four go round. It sits in the open middle of the
  table, leaning towards the dealer, and steps back only as far as it must
  to keep off names, the score and any message showing (`chooseInward`).
  Timing is `shuffleMs`/`dealRoundMs` in `GamePacing.ts`; the native table
  (`native/src/table.c`, `cmd_shuffle`) mirrors it
- The bid panel is one line (who holds the bid, and Pass, which the opener
  doesn't have) over the numbers, and nothing else; what a number is worth is
  only in its spoken label. A mouse click bids at once, a touch picks a higher
  bid first and the line asks for a second tap ("Tap 24 again"). The numbers go
  in one row, or in two even ones (`--across`), and they alone give the panel
  its width, so what the line says never changes its size. The Android app's
  panel looks the same
- **Styles** are in `ui/feel.css`, over the ones in `index.html`. Three rules hold everywhere: numbers are of one
  height (`lnum`, set once for `body`, `button` and `input`; add `tabular-nums` only where a number changes in
  place). A name breaks between words, never inside one: call `fitNames` (`ui/fitName.ts`) after putting names in
  the page. And two layouts that take turns meet at .49 and .5 (`max-width: 700.49px`, `min-width: 700.5px`), so a
  window a fraction of a pixel wide isn't left between them
- Every card in the fan lies on its left neighbour, also a raised one: `Hand.ts`
  keeps each in a layer of its own, and picking relies on it
- Touch plays are two-step (first tap arms/raises the card, second commits);
  mouse clicks and drags play directly. Unplayable cards dim while the
  server waits on the player.
- Installable as a PWA (`app/public/manifest.webmanifest` + icons; no
  service worker by design — the game needs the server anyway).
