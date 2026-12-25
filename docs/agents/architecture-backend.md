# Backend architecture

Read this before changing `game.rkt`, `server.rkt`, `storage.rkt`, `names.rkt` or `client.rkt`, or the message protocol.

### Backend (Racket)

Six main files with clear responsibilities:

- **`game.rkt`** — Pure game logic: card definitions (`card` prefab struct with name/rank/suit/point; the numeric rank doubles as trick strength J>9>A>10>K>Q>8>7), decks (`fresh-deck` for a match's first hand; after that `gather-tricks` picks up the last hand's tricks and `casual-shuffle` gives them 2 overhand shuffles and a cut, so hands keep some of a real table's pattern — `+casual-shuffles+` tunes it, see `docs/play-online-and-shuffle-plan.md`), dealing in packets of four (`deal-packets`), the auction (opener must bid ≥16, raises strictly higher, three consecutive passes end it; `#:first-player` rotates the opener), play validation (follow suit; must trump right after calling for the exposure), trick resolution honouring trump-exposure timing (`#:first-leader` rotates the lead), team scoring (`score-game`), and match scoring (`hand-game-points`: +1/−1 under bid 20, +2/−2 from 20; `match-winner` against `+match-target+` 6). No external dependencies; rackunit tests live in its `test` submodule.

- **`server.rkt`** — WebSocket service with three internal modules:
  - **User module**: `user` struct (connection, email, hand, comm-channel, pic-url), global `*connected-users*` hash
  - **Room module**: `game-room` serializable struct (host, name, members), global `*game-rooms*` hash keyed by host email. `*ended-rooms*` remembers, by name and for a day, tables that are gone: `'closed` (`close-room-and-notify!`: the host shut it before a match) or `'finished` (`end-match!`, friends' tables only), so an old invite link can say why. A new table under the same name forgets the entry
  - **Game module**: orchestrates a whole match per table — hand N's opener/leader is seat (N−1) mod 4, `hand-result` broadcasts game points after every hand, the game thread then blocks until the acting host sends `(next-hand <email>)`, and `match-over` ends it (target 6; the `MATCH-TARGET` env var shortens matches in tests). `match-state` collects each hand's won tricks; the gathered deck is the next hand's deck and rides in the live snapshot (`deck`), so a restored match still deals from it. A dropped player keeps their seat for `RECONNECT-GRACE` seconds (default 45): `connect-user` with the same email rebinds the seat's socket, `(rejoin <email>)` returns a `game-snapshot` built from the live `match-state` shadow the game thread maintains, and `player-disconnected`/`player-reconnected` keep the table informed. A seat lost for good (grace expiry or `(leave-game <email>)`) goes to the abandonment gate while other humans remain: `seat-abandoned` is broadcast and the survivors answer `(replace-with-bot …)` — `convert-to-bot!` re-identifies the seat's shared user struct in place, re-deals it its hand, and re-asks any pending request — or `(close-game …)` → `game-aborted`. The last human leaving (or a dead bot) closes the match. While an email is seated in a running match, `make-room`/`join-room` answer `(error already-in-match)` — a second game on the shared user struct would corrupt both — and the client responds by rejoining the match. Room changes push `(active-rooms …)` to every connected, unseated user so table lists stay live. Spawns threads for long-running game operations, uses Racket channels for async player communication
  - **Matchmaking (Play online)**, in the main module after the room helpers: one forming group (Quick only, so one pool). `(find-match <email>)` joins it, `(cancel-search …)` leaves it, `(play-bots-now …)` starts it now; every change pushes `(search-status ((found . n) (names . (…)) (seconds-left . s)))` to each human in it. The wait (constants grouped at the top of the section, each with an env override for tests): first searcher 5 s (`SEARCH-WAIT-ALONE`), or 10 s if anyone searched in the last 300 s (`SEARCH-WAIT-RECENT`, `SEARCH-RECENT-WINDOW`); a join extends it to at least 15 s from then (`SEARCH-WAIT-JOINED`); never past 30 s from the first start (`SEARCH-WAIT-CAP`); four humans start at once. The group's clock thread runs under `*game-custodian*`, and so does the match it starts. `start-online-match` (game module) seats the humans 0, 2, 1, 3 in search order, fills with bots, broadcasts `(room-members <name> <emails> 2)` and runs the match like `start-game`. Online matches never enter `*game-rooms*` (never listed, never joinable) and are marked in `*online-games*`: there a lost seat goes straight to `convert-to-bot!` with no `seat-abandoned` vote (the last human leaving still closes it). The live snapshot carries `(online . #t/#f)` so a restored online match stays online. A searcher whose socket closes is dropped. Every search ends in one anonymous `searches` row.

- **`listener.rkt`** — The door: opens the port and takes WebSocket connections, with the limits below. It sits on
  modules inside the `rfc6455` package, so that is pinned to one commit, in the `Dockerfile` and in `ci.yml`.

- **`names.rkt`** — What players may call themselves and their tables (`clean-player-name`, `tidy-text`); see Names below.

- **`storage.rkt`** — SQLite persistence (Racket `db` lib, one worker thread
  fed by an async-channel; every call no-ops gracefully when storage is
  off). Also `reports` (Android diagnostics) and `searches` (the Play online
  search log: start, wait, humans found, outcome, and the least time left
  when someone joined — no email, name or id; 30 days; `searches.rkt` prints
  a per-day summary). The core three tables: `live_matches` (one resume row per running match,
  written before every hand and at each hand's end — a crash resumes at the
  top of the interrupted hand), `matches` (history), `players` (leaderboard;
  keyed on the stable id suffix of the email so renames keep history; bots
  never recorded). `restore-live-matches!` at boot turns rows back into
  running matches: human seats become rejoinable "ghosts" inside their
  reconnect grace, bot seats get fresh bots. A row that can't be restored, that was lost more than 6 hours
  ago, or whose player is at another table by now is closed, so it can't come back at a later start.
  `start-and-restore!` does this once the port is open, because the bots connect through it. Until it's done
  (15 seconds at most) other players' `connect-user` and `room-status` wait for their answer.
  A paused solo match that can't get its bots when its player returns stays paused, and their connection is
  ended, so the app reconnects and asks again.

- **`client.rkt`** — Bot client. `client-lambda` is the AI loop; per-hand memory lives in the `state` struct (hand, known trump, exposure, cards seen, must-trump obligation). The heuristics are pure, unit-tested helpers: `bid-appetite`/`choose-bid` (expected team points ≈ 14 + P/2 from the first four cards, long-suit bonus, never past 21; the opener always bids), `choose-trump-suit` (longest suit, points break ties), and `choose-play` (cheapest sufficient winner, feed a winning partner, dump low value saving tens, ruff rich tricks, call the exposure when void on a worthwhile trick, lead boss cards tracked against `seen`). `simulate-game` runs a full 4-player game for testing.

### Concurrency Model

Each player has an async-channel on their `user` struct; the WebSocket
listener `async-channel-put`s game messages into it, and the match thread
reads the active player's channel with 1-second `sync/timeout` polls. Once a
second `check-liveness!` runs over all four seats — that is where
disconnect grace, reconnection notices, and the abandonment gate live, so
no wait can hang forever. What a match waits for goes through `ask-seat!` and
`receive-datum`: one deadline per turn, kept in the `match-state`. One `user` struct per identity is shared by the
room and the match and mutated in place (connection rebinds on reconnect,
hands reset per hand, email changes on bot takeover) — never copy it.

**Custodian rule (learned the hard way):** web-server shuts down each
connection's custodian the moment it ends, silently killing any thread and
socket that belongs to it. A thread killed while it holds a lock, or while it is
inside an `equal?`-based hash table, leaves that locked for everyone until a
restart. So `connection-handler` runs every message, and the cleaning up after a
connection, in a `detached` thread under `*game-custodian*`, and threads started
from `dispatch` inherit that. Bot sockets and threads go under `*bot-custodian*`.
Still name the custodian where something long-lived starts: match threads, the
search clock. Regression coverage: the host-at-gate scenario in tests.rkt.

**One seat per player:** a player is at one table, in the search, or in one match.
Whatever decides that (make, join, leave, kick, a dropped connection, `find-match`,
the start of a match) runs under `with-seating-lock`, because messages are answered
on separate threads. Take it before the search lock, never inside it, and don't wait
for anything (a bot connecting, say) while holding it.

**Sending:** never call `ws-send!` on a player's connection. `send-datum`, or
`send-message!` for a bare connection, puts the message in that connection's
queue (the `outbox` module) and returns at once; one thread per connection writes
it out. That keeps two messages from mixing on the wire, and keeps a player who
has stopped reading from holding up a match, the search lock or a broadcast. A
connection with over a million characters waiting is ended.

**However a connection ends** (closed, reset, unreadable, silent past the idle
timeout, or given up on), the same detached thread notices, lets the messages
already sent finish, and runs `handle-disconnect`.

**Messages for a match** are checked by `game-message?` before they reach the
player's channel, because an error inside the match thread ends the game for the
whole table. A new one that carries a value needs a line there.

**Limits on a connection**, so nobody can use up the machine:
- One player. `connect-user` for another id gets `(error not-your-player)`. The same id under a new name is a
  rename from an app without `set-name`: whatever table the old name sat at is left, and during a match it gets
  `(error already-in-match)`. On another connection it is the same player coming back (see Names).
  A name claimed in the standings arrives through `get-standings` and needs no new `connect-user`.
- Messages of at most 64 KB (`+message-limit+`), which leaves room for the longest diagnostics report with every
  character escaped. A longer one ends the connection before it is read. `limited-port` checks this, because
  `rfc6455` itself reads a frame of any length into memory.
- 200 messages at once and 20 a second over time (`+burst+`, `+per-second+`). Past that the server reads more
  slowly; nothing is dropped. Bots are exempt.
- Emails of at most 200 characters, table names of 400.
- `read-message` reads plain names, numbers, strings, `#t`, `#f` and cards, and refuses the rest of what Racket's
  reader takes. A client that sends anything new needs a look at `+message+`.

**Health check.** `GET /health` on the game's port makes a table with a bot at it and takes it down again
(`try-a-table`), so it fails when a lock, the bots or the database is stuck, which an open port doesn't show.
Players never see that table, nothing is recorded, and an answer is kept for 10 seconds.

**Logs** name what was sent and by whom, never what was in it: `put-bid from player k3x9ab`. Use `log-name`,
`log-table`, `message-type` and `error-text` for anything new, so that no card, trump, player id, key or name gets
into them (a table's name holds its host's). What the logs call a player or a table changes when the server restarts.

### Message Protocol

All communication uses s-expressions over WebSocket text frames:
- Requests: `(symbol arg1 arg2 ...)` — e.g., `(connect-user "email" "pic-url" "key")`
- Table names are unique among open tables and running matches. When `make-room` asks for one that's taken, the
  host is sent `(table-name "<name> (2)")` before `room-created`. Apps that don't know this message still work:
  `name-table` takes the name they asked for as their own table's, and a link with that name opens the table
  when no other has it.
- Responses: symbols or lists — e.g., `'room-created`, `(room-members ...)`
- Dispatch in `server.rkt` uses `case` on the leading symbol
- User-scoped messages include email as first argument
- **Who sees whose email:** only its owner. Everyone else gets a stand-in of the same shape (`public-email`:
  the name, then six characters from a secret made at each start), which is good for the avatar colour and for
  `kick-from-room`, and nothing else. `datum-for` swaps them in for every push and reply, so **a new message that
  names players must be added to `datum-for`**; the "no real ids" test in `tests.rkt` watches for one that isn't.
  Logs and the saved matches keep the real ones. A client finds itself in a member list by its own email.
- **Names** (`names.rkt`, `set-name!`, `send-as-seen!`) travel apart from emails, in any script:
  - `(set-name "<what the player typed>")` → `(name-set "<name>")`, the name as others see it: NFC, no invisible,
    control or direction characters, single spaces, 20 characters as people count them. `""` means there is none to
    show (nothing was left, or it was `Player`, `Guest`, or one the game could have, like `Bot 7` or `Server`): show
    "Player". A name that isn't a string gets `(error invalid-message)`.
  - Send it **before `connect-user`** on every new connection, always with the player's current name (or `""`), and again
    on the same connection whenever they change it, also during a match. Nothing else changes with a rename. Don't
    send a new `connect-user` for it, and go on using the same email until the connection ends. Older servers answer
    `invalid-request`.
  - From then on that connection, and no other, is sent `(player-names ((<email> "<name>") …))`: just before the first
    message that has a player's email in it, and again when their name changes. The emails are the ones in the
    messages, the app's own player's included. Keep them in a map for as long as the connection lasts, and when a
    `player-names` comes, draw the names again. This covers every message with emails: `active-rooms`, `room-members`,
    `game-snapshot`, `search-status` (use `members`; `names` has only the letters from the emails), `seat-replaced` and
    so on. Bots are never in it. For an email that isn't in the map, go by its letters as before; for `""`, show "Player".
  - `standings` and `leaderboard` have the names in their `name` fields, for every app.
  - An app that never sends `set-name` gets none of this. Its player goes by the letters in front of their email, which
    others are told as a name too, or by the last name they gave from this id.
  - The email stays `<letters>-<id>@game.local`, with the letters made from the name as before, since installed apps show
    those. The id alone is the player: someone in a match or at a table who connects with other letters keeps their
    seat, and the server uses the email they sat down with while their own app sees the one it sent (`email-here`,
    `call-player!`).
  - Names are kept in `player_names` with `chosen = 1`, which the letters of an email never replace. That is also where a
    match put back after a restart finds the names of players who aren't back yet, so saved matches hold none.
  - Table names: send `<name>'s table #<tag>` with the name from `name-set` ("Player" for `""`). The server tidies a
    table's name in the same way and sends `(table-name …)` when that changed it. An invite link may hold any script,
    percent-encoded as UTF-8; the table is found however the link spells the same letters.
- Strings go out with only `"` and `\` escaped, by a backslash. `message-text` sees to that, since `write` would spell ZWJ as
  `\u200D`, which the apps don't read.
- **Who may say what:** an email proves nothing by itself. A connection
  becomes a player with `(connect-user <email> <pic> <key>)`, where the key is a random secret the app made on the
  device. The first key an id arrives with is the id's for good (`claim-player-id!`, hashed in `player_keys`), and
  after that any other key, or none, gets `(error wrong-player-key)`. An id that never had a key still connects
  without one, for Android apps from before keys; so that ids can't be found by trying them, one address (Fly's
  `Fly-Client-IP`) gets `+unproven-ids+` of those per ten minutes, then `(error too-many-players)`. Nothing may
  confirm a guessed id, so `get-standings` gives personal figures only to their owner. `dispatch` then refuses any message whose sender isn't the
  connection's own player (`(error not-your-player)`, or `user-not-connected` from a connection with none), and
  only a table's host may `start-game` or `add-bot-to-room` (`(error not-host)`). **A new message that names its
  sender must be added to `message-sender`.** Bots use `bot-key`, made afresh at each start. Never log a key.
- Play online: `(find-match <email>)` → pushed `(search-status …)` (the reply frame is a bare `searching` ack), `(error already-in-match)`, `(error already-searching)` or `(error user-not-connected)`; `(cancel-search <email>)` → `search-cancelled`; `(play-bots-now <email>)` → `match-starting` (or `not-searching` once the group has gone)
- `(room-status <name>)` → `(room-status <name> <state> <seated> <target>)`, state one of `open`, `full`,
  `playing`, `finished`, `closed` or `gone` (unknown). It needs no user: an invite link asks it on a
  connection of its own before offering to join (web `checkTable`, Android `checkTable` in `GameSession.kt`).
  A join that is turned away anyway (`no-such-room`, `room-full`) asks again, so the start screen says why.
- One seat per player:
  - `(join-room <name> <email>)` for a table you already sit at gives your seat back: the whole table is pushed
    `room-members`, and you get `room-joined`. That is also how a reconnecting client returns to its lobby, the
    host included. The host is always last in the member list.
  - `(make-room …)` for the table you already host keeps its guests: `room-created`, then `room-members`, then `(done)`.
    The target asked for now replaces the old one.
  - Joining or making another table leaves the one you were at (or closes it, if you host it) and ends your search
    (`search-cancelled`). `find-match` also leaves or closes your table.
- Away from a waiting table: when a member's connection drops, their seat is kept for `LOBBY-HOLD-SECONDS`.
  - The others get `(room-members <name> <members> <target> <seats> (<away email> …))`, where the last part is left out
    when nobody is away, and `(player-disconnected <email> <seconds>)`, which older apps show too. Someone who joins
    meanwhile gets the same. The table stays joinable.
  - The member is back once they send `join-room` (or the host `make-room`) again, not when they merely connect. Then
    `(player-reconnected <email>)` and `room-members` go out.
  - `start-game` meanwhile answers `(start-game-failed room-not-ready (<away email> …))`. Without the last part, the
    table isn't full.
  - When the time runs out they have left: a guest's seat is free, a host's table closes. `leave-room` acts at once.
- A newer connection takes over with its first message that plays (`rejoin`, `find-match`, `join-room` and so on: any
  that `message-sender` lists, `start-game` or `add-bot-to-room`), not with `connect-user` alone. One that only asks for
  the standings takes nothing over: the Android app opens one when it starts, and it can arrive late, when the player
  is already in a match on the next. When the old connection has already closed, `connect-user` is enough.
- The old one alone gets `(session-replaced)`. After that it can't act for the player
  (`(error user-not-connected)`), and its closing changes nothing. A client must not reconnect by itself on this
  message, or two tabs would fight over the seat. A new connection that plays takes the player back.
- The vote on a lost seat (friends' tables): `(seat-abandoned <seat> <email>)`, answered with `replace-with-bot` or
  `close-game`.
  - If the missing player returns first, the vote is called off with `(seat-replaced <seat> <their own email> <members>)`,
    since that closes the panel in every app, then `(player-reconnected <email>)`. So a `seat-replaced` that names
    a person, not a bot, means they are back. A deliberate `leave-game` can't be undone this way.
  - A voter who drops keeps the usual `RECONNECT-GRACE`. Their `rejoin` gets the snapshot, with `(vote . ((seat . n)
    (email . e)))`, and right after it `seat-abandoned` again, for apps that don't read that field.
  - Whoever sends `leave-game`, the first to go or a voter, is out within a second, whatever the others decide: they can
    sit down elsewhere, and hear no more of that match, not even `game-aborted`. The seat waits without them
    (`step-out!`) and looks the same to the others. A voter's seat comes up in a vote of its own, `seat-abandoned` right
    after the first one's `seat-replaced`. When nobody is left to vote, the match closes.
  - `(rejoin …)` answers `(no-running-game replaced)` when a bot took the seat over while the player was gone.
  - The turn's clock stands still during a vote, and a new `turn-timer` follows it.
- Hands won: `hand-result`, `match-over` and the snapshot carry `(hands-won . ((evens . n) (odds . n)))` for this
  match, by server seat. It is saved in the live snapshot, and is `#f` for a match an older server saved without it.
- Time limits: with each request the table gets `(turn-timer <seat> <seconds>)`: for a bid (`BID-SECONDS`), the trump
  (`TRUMP-SECONDS`) and a card (`TURN-SECONDS`), and at the end of a hand for whoever deals the next
  (`NEXT-HAND-SECONDS`). A turn has one deadline. A rejected answer is asked for again with the time that is left.
  - When a bid, trump or card runs out, `(timed-out <seat>)` goes out first, then what the server did, as if the
    player had: `bid-placed`, `trump-selected` or `played`. The next hand is simply dealt.
  - The bidder's own copy is `(trump-selected <suit>)`, everyone else's `(trump-selected)`. When the server chose, a
    client that didn't say protocol 3 or later is also sent a `game-snapshot`, the only way it can learn the suit.
  - The snapshot has `turn-ends-in` for the bid, trump or card and `next-hand-in` between hands (whole seconds, or `#f`).
  - While the only human at a table is disconnected, the clock stands still.
- The clock for a card: with each `play-card` request the table gets
  `(turn <seat>)` and `(turn-timer <seat> <seconds>)`. The app answers `(turn-seen <email>)` once the turn is
  on screen, which restarts that seat's clock from then, once a turn and never past twice `TURN-SECONDS`
  from the request (a fresh `turn-timer` goes out). When the time runs out the server plays a random card
  from `legal-plays` (`game.rkt`, which honours the must-trump rule after a call), broadcasts
  `(timed-out <seat>)` and then the usual `played`. Everyone is timed, for bids and the trump too, except
  players whose `client-hello` said `android` with a protocol before 2 (0.2 and older): that app can't show
  what was done for it. The website says protocol 1 and is timed.
- `(diagnostics "<json>")` from the Android app goes to the `reports` table, kept 30 days, and is never
  logged whole. It needs no user. See `android/README.md`, "Diagnostics".
