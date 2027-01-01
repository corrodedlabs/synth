# Backend architecture

Read this before changing `game.rkt`, `server.rkt`, `storage.rkt`, `names.rkt` or `client.rkt`, or the message protocol.

### Backend (Racket)

Six main files with clear responsibilities:

- **`game.rkt`** — Pure game logic: card definitions (`card` prefab struct with name/rank/suit/point; the numeric rank doubles as trick strength J>9>A>10>K>Q>8>7), decks (`fresh-deck` for a match's first hand; after that `gather-tricks` picks up the last hand's tricks and `casual-shuffle` gives them 3 riffles and a cut, see Shuffling below), dealing in packets of four (`deal-packets`), the auction (opener must bid ≥16, raises strictly higher, three consecutive passes end it; `#:first-player` rotates the opener), play validation (follow suit; must trump right after calling for the exposure), trick resolution honouring trump-exposure timing (`#:first-leader` rotates the lead), team scoring (`score-game`), and match scoring (`hand-game-points`: +1/−1 under bid 20, +2/−2 from 20; `match-winner` against `+match-target+` 6). No external dependencies; rackunit tests live in its `test` submodule.

- **`server.rkt`** — WebSocket service with five internal modules:
  - **Basics module**: reading a setting (`env-number`), the clock, and what is remembered for a day
  - **Outbox module**: each connection's queue of outgoing messages, see Sending below
  - **User module**: `user` struct (connection, email, hand, comm-channel, pic-url), global `*connected-users*` hash, bots' connections, names, and what each viewer may see of an email
  - **Room module**: `game-room` struct (host, name, members, target), global `*game-rooms*` hash keyed by host email, who sits where, and the seats held for members who dropped. `*ended-rooms*` remembers, by name and for a day, tables that are gone: `'closed` (`close-room-and-notify!`: the host shut it before a match) or `'finished` (`end-match!`, friends' tables only), so an old invite link can say why. A new table under the same name forgets the entry
  - **Game module**: orchestrates a whole match per table — hand N's opener/leader is seat (N−1) mod 4, `hand-result` broadcasts game points after every hand, the game thread then blocks until the acting host sends `(next-hand <email>)`, and `match-over` ends it (target 6; the `MATCH-TARGET` env var shortens matches in tests). `match-state` collects each hand's won tricks; the gathered deck is the next hand's deck and rides in the live snapshot (`deck`), so a restored match still deals from it. A dropped player keeps their seat for `RECONNECT-GRACE` seconds (default 45): `connect-user` with the same email rebinds the seat's socket, `(rejoin <email>)` returns a `game-snapshot` built from the live `match-state` shadow the game thread maintains, and `player-disconnected`/`player-reconnected` keep the table informed. A seat lost for good (grace expiry or `(leave-game <email>)`) goes to the abandonment gate while other humans remain: `seat-abandoned` is broadcast and the survivors answer `(replace-with-bot …)` — `convert-to-bot!` re-identifies the seat's shared user struct in place, re-deals it its hand, and re-asks any pending request — or `(close-game …)` → `game-aborted`. The last human leaving (or a dead bot) closes the match; a player alone with bots who only dropped has it paused instead (see The solo pause). While an email is seated in a running match, `make-room`/`join-room` answer `(error already-in-match)` — a second game on the shared user struct would corrupt both — and the client responds by rejoining the match. Room changes push `(active-rooms …)` to every connected, unseated user so table lists stay live. Spawns threads for long-running game operations, uses Racket channels for async player communication
  - **Matchmaking (Play online)**, in the main module after the room helpers: one forming group (Quick only, so one pool). `(find-match <email>)` joins it, `(cancel-search …)` leaves it, `(play-bots-now …)` starts it now; every change pushes `(search-status ((found . n) (names . (…)) (seconds-left . s)))` to each human in it. The wait (constants grouped at the top of the section, each with an env override for tests): first searcher 5 s (`SEARCH-WAIT-ALONE`), or 10 s if anyone searched in the last 300 s (`SEARCH-WAIT-RECENT`, `SEARCH-RECENT-WINDOW`); a join extends it to at least 15 s from then (`SEARCH-WAIT-JOINED`); never past 30 s from the first start (`SEARCH-WAIT-CAP`); four humans start at once. The group's clock thread runs under `*game-custodian*`, and so does the match it starts. `start-online-match` (game module) seats the humans 0, 2, 1, 3 in search order, fills with bots, broadcasts `(room-members <name> <emails> 2)` and runs the match like `start-game`. Online matches never enter `*game-rooms*` (never listed, never joinable) and are marked in `*online-games*`: there a lost seat goes straight to `convert-to-bot!` with no `seat-abandoned` vote (the last human leaving still closes it). The live snapshot carries `(online . #t/#f)` so a restored online match stays online. A searcher whose socket closes is dropped. Every search ends in one anonymous `searches` row.

- **`listener.rkt`** — The door: opens the port and takes WebSocket connections, with the limits below. It sits on
  modules inside the `rfc6455` package, so that is pinned to one commit, in the `Dockerfile` and in `ci.yml`.

- **`names.rkt`** — What players may call themselves and their tables (`clean-player-name`, `tidy-text`); see Names below.

- **`storage.rkt`** — SQLite persistence (Racket `db` lib, one worker thread
  fed by an async-channel; every call no-ops gracefully when storage is
  off). Also `reports` (Android diagnostics) and `searches` (the Play online
  search log: start, wait, humans found, outcome, and the least time left
  when someone joined — no email, name or id; 30 days; `searches.rkt` prints
  a per-day summary). The other tables are under Tables below. The core three: `live_matches` (one resume row per running match,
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

- **`client.rkt`** — Bot client. `client-lambda` is the AI loop; per-hand memory lives in the `state` struct (hand, known trump, exposure, cards seen, must-trump obligation). The heuristics are pure, unit-tested helpers: `bid-appetite`/`choose-bid` (expected team points ≈ 14 + P/2 from the first four cards, long-suit bonus, never past 21; the opener always bids), `choose-trump-suit` (longest suit, points break ties), and `choose-play` (cheapest sufficient winner, feed a winning partner, dump low value saving tens, ruff rich tricks, call the exposure when void on a worthwhile trick, lead boss cards tracked against `seen`). `spawn-bot` runs the loop on a thread of its own.

### Shuffling

A match's first hand is dealt from a random deck. After that `casual-shuffle` gives the last hand's tricks 3 riffles and
a cut (`+casual-shuffles+`). That is as good as random; fewer, or overhand shuffles, leave cards of one trick together, so
that players see the same cards side by side hand after hand. Measured over 10,000 to 20,000 deals of four cards at a
time, from tricks played with random legal cards:

| Deck, then a cut | Average longest suit in a hand | A hand gets 3 or 4 cards of a given trick |
|---|---|---|
| Random | 3.31 | 16% |
| Gathered, not shuffled (nor cut) | 4.28 | |
| 1 riffle | 3.45 | 36% |
| 2 riffles | 3.33 | 17% |
| 3 riffles | 3.32 | 16% |
| 1 overhand shuffle | 3.57 | 48% |
| 2 overhand shuffles | 3.47 | 35% |
| 3 overhand shuffles | 3.42 | 28% |

A test in `game.rkt` keeps the last column below 21%. The shuffle the apps draw is only a picture: it shows overhand
shuffles, and its cards are face down and stand for nothing.

### How long Play online waits

| Situation | Bots fill the table after |
|---|---|
| First searcher, nobody else searched in the last 5 minutes | 5 s |
| First searcher, someone did | 10 s |
| A second or third player joins | at least 15 s from then |
| In any case | 30 s from the first searcher's start |
| Four players | at once |

`searches.rkt` shows when to change this (the command is in `CLAUDE.md`). Make it longer when over 20% or so of the
searches find someone in the last few seconds of the wait, and shorter when many people press "Play with bots now" before
the end. If searches come at random, someone else searches within 10 seconds either way in about 5% of cases at 10
searches an hour, 15% at 30, and 40% at 100.

### The solo pause

When the only human in a match drops and their grace runs out, the match isn't ended: it raises `exn:solo-suspend`, and
`suspend-match!` lets the bots go and keeps a snapshot, in `*paused-matches*` and as a `live_matches` row with
`(paused . #t)`. It stays for `SOLO-PAUSE-SECONDS` (6 hours). Meanwhile the player counts as being in a match, so
`make-room`, `join-room` and `find-match` answer `(error already-in-match)`.
- `rejoin` wakes it (`resume-paused-match!`) with new bots, from the start of the hand it stopped in, or the next hand
  when it stopped between two.
- `leave-game` closes it.
- A thread (`ensure-pause-sweeper!`) closes the ones whose time is up, and counts each as abandoned.
- After a restart it goes back into `*paused-matches*`, and no bots are made until the player returns.

### Who is here, and invites

The section "Who is here, and inviting them" in `server.rkt`, with the lists in `storage.rkt` and notifications in
`push.rkt`.

- **The sender is always the connection's own player.** None of these messages carries an email, and players are named
  to each other by a `public_id` (`p` and 16 hex digits) that says nothing about their id.
- **Here** means that an app has said `(watch-players #t)`: it is open and on screen. Someone connected in the background
  is away. The website and the Android app keep a connection on the start screen for this.
- **Who is listed:** players with a name who haven't hidden themselves (`list-me`), seen in the last 3 days, 60 at most,
  and nobody who has blocked the asker or been blocked by them. They are listed by default. Whoever sits at the asker's own table is
  left out. The Android app has **Block** on the shelf that a tap on a player brings up; there is no way
  back yet. `block-player` takes the public id from the list, or somebody at the sender's own table as the sender sees them,
  and ends any live invite between the two. No app has a button for `list-me`; the server still answers it.
- **A live invite** needs a waiting table of the sender's with a seat free and a player who is available. It lasts
  `INVITE-SECONDS`. Its clock runs under `*game-custodian*`. Accepting is an ordinary `join-room`.
- **A left invite** waits up to 7 days for a player who is away, one from each player to each, 10 a day. The apps show it
  on a card when the player returns, once (`seen-left-invite`).
- **A notification** goes out with a left invite, if the player's phone has given a token: at most 3 a day for each phone,
  and none between 23:00 and 08:00 by its clock (the invite still waits). `push!` only queues; one thread sends, so
  Firebase being slow holds up nobody. A token that Firebase calls unregistered is deleted.
- **Counts:** `sh /app/rows.sh invites 7` prints how many were sent, accepted and so on by day, linked to nobody.

### Tables

All are made at the start if they are missing (`+schema+` in `storage.rkt`). A change to them must only add, so that the
server before can still run on the same file: that is how a release is rolled back.

| Table | A row is | Kept |
|---|---|---|
| `live_matches` | a running or paused match, as its snapshot | until it ends |
| `matches` | a finished match, with its players' emails | for good |
| `players` | a player's matches played and won, for `get-leaderboard` | for good |
| `player_names` | a player's name; `chosen` is 1 for one given through `set-name` | for good |
| `player_keys` | the hash of a player's key | for good |
| `standings_events` | a hand or a match one human finished, with its points | for good |
| `standings_totals` | those added up: a player's day (UTC), or all time as day -1 | for good |
| `sessions_daily` | a player who connected on a day, by platform | for good |
| `match_events_daily` | a day's matches completed and abandoned, by platform | for good |
| `directory` | a player as others see them: `public_id`, whether listed, when last here | for good |
| `played_together` | two players who finished a match together | for good |
| `blocks` | a player who stopped invites from another | for good |
| `left_invites` | an invite waiting for someone who is away | 7 days |
| `push_tokens` | where a phone takes notifications, 5 a player at most | until turned off, or Firebase refuses it |
| `invites_daily` | a day's invites sent, accepted, left and so on, linked to nobody | for good |
| `searches` | a Play online search, linked to nobody | 30 days |
| `match_abandonments` | a match that wasn't finished: platform, online or private, target, humans, hand, stage, reason, duration; linked to nobody | 30 days |
| `reports` | an Android diagnostics report | 30 days, 500 a day at most |

- **Standings:** a hand won is 2 points. A match won is 10 (Quick) or 15 (Classic), and 5 more when at least two humans
  played. The trigger `count_standings_event` keeps `standings_totals` from every new event, so write only events.
  `standings` reads the totals: "this week" is the last 7 days, whole days from the totals and the first part of one from
  the events. Only named players with points are listed.
- **Abandonments:** the reason is `leave`, `disconnect-timeout`, `pause-expired`, `bot-died` or `other`.
  `abandonments.rkt` prints a summary per day.
- **Ops metrics:** `(ops-metrics "<token>")` answers the Corroded Ops dashboard with JSON: players per day, week and month
  and matches completed, for the website and Android, the last day's diagnostics reports, connections, matches running or
  paused, uptime and memory (`ops-metrics-json`). The token is `OPS_METRICS_TOKEN`; without it set, the answer is always
  `(error unauthorized)`.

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
the start of a friends' match) runs under `with-seating-lock`, because messages are
answered on separate threads. Don't wait for anything (a bot connecting, say) while
holding it.
The one exception is the start of an online match, which the search's clock or
`play-bots-now` sets off under the search lock alone. `reserve-online-match!` marks
its humans as playing before that lock is let go, so `make-room` and `join-room`, which
first take the player out of the search, look once more whether they are in a match.

**Lock order:** the seating lock comes first. While holding it, code may take the search,
join, users or paused lock, or send (which takes `*told-lock*`). The join lock may take
the paused one, and the search and vote locks may send. Nothing that holds another lock
takes the seating lock, and nothing is taken while holding the users, paused or told
lock. `*unproven-lock*`, `*probe-lock*` and `*unsaved-keys-lock*` are held only around
their own data, the last also while asking the first. They are plain semaphores: a
thread that takes one it already holds waits for ever.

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

Every message is one s-expression in a WebSocket text frame. `dispatch` checks who sent it and `answer-message`
(`server.rkt`) answers it. The two lists below are complete; keep them so. Then come the parts that need explaining.

- `<email>` in a request is the sender's own.
- Seats are 0 to 3 in the order of the member list; 0 and 2 are partners ("evens"), and so are 1 and 3 ("odds").
  At a friends' table the first person to come sits at 2, as the host's partner; bots leave that seat for last.
- A field that holds a list, `(members . (a b))` here, goes over the wire as `(members a b)`: that is the same thing.
- A card is `#s(card jack 7 heart 3)`: name, strength, suit, points. Suits are `club`, `diamond`, `heart` and `spade`.
- An answer goes to the sender alone. Every request can also be answered `(error not-your-player)` or
  `(error user-not-connected)` when it names a player, `(error invalid-message)` when it can't be read, or
  `(error "<text>")` when handling it failed.

#### What a client sends

| Message | Answer |
|---|---|
| `(client-hello <platform> <version>)`: `"web"` or `"android"`, first on a connection | `(protocol-ok <version>)`, or `(update-required <lowest version>)` |
| `(set-name "<typed>")` | `(name-set "<name>")` |
| `(connect-user <email> <pic-url> [<key>])` | `user-connected` or `user-reconnected`; errors `wrong-player-key`, `too-many-players`, `not-your-player`, `already-in-match`, `user-not-connected` |
| `(make-room <email> <name> [<target>])`: a target from 1 to 10, else 6 | `room-created`, or `(done)` for the sender's own table (`room-created` was pushed before it); errors `already-in-match`, `user-not-connected` |
| `(join-room <name> <email>)` | `room-joined`; errors `no-such-room`, `room-full`, `already-in-match`, `user-not-connected` |
| `(leave-room <name> <email>)`: a host closes the table | `room-left`; errors `no-such-room`, `not-a-member` |
| `(kick-from-room <name> <email> <member>)`: host only | `user-kicked`; errors `not-host`, `no-such-room`, `not-a-member`, `cannot-kick-host` |
| `(make-partner <name> <email> <member>)`: host only; the member and whoever sits across from the host change places | `partner-made`; errors `not-host`, `no-such-room`, `not-a-member`, `cannot-partner-host` |
| `(add-bot-to-room <name> [<seat>])`: host only | `bot-added`, `(seat-taken)`; errors `room-full`, `not-host` |
| `(room-status <name>)`: needs no player | `(room-status <name> <state> <seated> <target>)` |
| `(get-active-rooms)`: needs no player | `(active-rooms (((host . <email>) (name . <name>) (members . (<email> …)) (target . n)) …))`, waiting tables only |
| `(start-game <name>)`: host only | `(game-started)` at once, then `(start-game-failed <why> [(<away email> …)])` if it can't: `room-not-ready` or `game-already-started`; error `not-host` |
| `(put-bid <email> <number or pass>)` | `(done)`; if the bid isn't allowed, `(error invalid-bid)` or `(error must-open-bid)` follows |
| `(selected-trump <email> <suit>)` | `(done)` |
| `(card-played <email> <card or expose-trump>)` | `(done)`; if it isn't allowed, `(error invalid-card)`, `(error invalid-expose)` or `(error must-play-trump)` follows, and the request is sent again |
| `(turn-seen <email>)` | `(done)` |
| `(next-hand <email>)`: the acting host's counts, others' are ignored | `(done)` |
| `(replace-with-bot <email>)`, `(close-game <email>)`: votes on a lost seat | `(done)` |
| `(leave-game <email>)` | `(leaving)`, or `not-in-a-game` |
| `(rejoin <email>)`, after `connect-user` | `(game-snapshot <fields>)`, `(done)` when the snapshot and a vote were pushed instead, `(no-running-game)`, `(no-running-game replaced)`, or `(error match-not-ready)` and the end of the connection |
| `(emote <email> <id>)`: `nice`, `ouch`, `wow`, `think`, `laugh` or `fire` | `emote-sent`, `emote-throttled` (under 200 ms after the last), `invalid-emote`, `not-in-a-game` |
| `(find-match <email>)` | `searching`; errors `already-searching` (after a fresh `search-status`), `already-in-match`, `user-not-connected` |
| `(cancel-search <email>)` | `search-cancelled`, or `not-searching` when the match has already formed: the player is in it |
| `(play-bots-now <email>)` | `match-starting`, or `not-searching` |
| `(get-standings <email> [week or all])`: needs no player | `(standings ((window . …) (you . <fields>) (rows . (<fields> …))))`. `you` has figures only for the connection's own player |
| `(get-leaderboard)`: for Android 0.1 to 0.4 | `(leaderboard ((<name> <played> <won>) …))` |
| `(diagnostics "<json>")`: needs no player | `(done)`, or `(error report-refused)` |
| `(ops-metrics "<token>")` | `(ops-metrics-ok "<json>")`, or `(error unauthorized)` |
| `(watch-players #t)`, or `#f` | `(done)`, and the pushes below from then on |
| `(get-players)` | `(players ((you . ((id . "…") (name . "…" or #f) (listed . #t))) (players . (((id . "…") (name . "…") (status . available) (ago . <seconds>) (together . #t) (invited . #f)) …))))`. `status` is `available`, `at-table`, `searching`, `in-match` or `away` |
| `(list-me #t)`, or `#f` | `(listed #t)` |
| `(invite-player "<id>")`, `(leave-invite "<id>")` | `(invite-result "<id>" <word>)`: `sent` or `left`, else why not: `already`, `too-many`, `wait`, `away`, `busy`, `full`, `no-table`, `no-name`, `hidden`, `gone` |
| `(decline-invite <n>)`, `(seen-left-invite "<id>")` | `(done)` |
| `(block-player "<id>")` | `(player-blocked "<id>")` |
| `(push-token "<token>" <minutes from UTC> <invites?> <reminders?>)`, `(forget-push-token "<token>")` | `(done)` |
| `(ping)` | `pong` |
| anything else | `invalid-request` |

#### What the server sends by itself

| Message | To whom, and when |
|---|---|
| `(active-rooms …)` | Every connected player who isn't at a table or in a match, when a table changes. Only Android 0.1 uses it |
| `(player-names ((<email> "<name>") …))` | A connection that sent `set-name`, before the first message with that email and when the name changes |
| `(session-replaced)` | A player's old connection, when a newer one takes over |
| `(table-name <name>)` | The host, before `room-created`, when the table isn't called what they asked for |
| `(room-members <name> <emails> <target> [<seats> [<away emails>]])` | A waiting table, at each change. `seats` is four emails by seat, `""` for an empty one. At the start of a match it comes without `seats`, and the emails are in seat order |
| `(room-closed <name>)` | The guests, when the host closes the table |
| `(removed-from-room <name>)` | A player the host removed |
| `(search-status ((found . n) (names . (…)) (members . (…)) (seconds-left . s)))` | Everyone in the search, at each change |
| `search-cancelled` | A searcher who sat down at a table instead, or whose match couldn't start |
| `(players-online <n>)` | Everyone who is here: how many others are, when it changes |
| `(invited ((invite . n) (id . "…") (name . "…") (table . "…") (seated . n) (target . n) (seconds . n)))` | The player invited |
| `(invite-over <n>)` | The same player, when that invite can't be taken any more |
| `(invite-answer "<id>" <word>)` | Who invited them: `accepted`, `declined`, `no-answer` or `closed` |
| `(left-invites (((id . "…") (name . "…") (status . …) (ago . <seconds>)) …))` | A player who comes back to invites left for them |
| `(hand <email> <cards>)` | That player: four cards, twice a hand |
| `(turn <seat>)`, `(turn-timer <seat> <seconds>)` | The match: whose turn it is, and how long they have |
| `(request-bid <lowest>)` | The player whose turn it is |
| `(bid-placed <seat> <number or pass>)` | The match |
| `(choose-trump)` | The highest bidder |
| `(trump-selected [<suit>])` | The match; only the bidder's has the suit |
| `(bid-result (<bid> . <seat>))` | The match, when the trump is chosen |
| `(play-card (cards-played . (<card> …)) (game-state . ((trump-suit . <suit or #f>) (first-suit . <suit or #f>))))` | The player whose turn it is. The trump is `#f` until it is shown |
| `(played <seat> <card>)`, `(played <seat> expose-trump <suit>)` | The match |
| `(timed-out <seat>)` | The match, before what the server did for that player |
| `(points-won #hash((<seat> . <points>) …))` | The match, after the last trick |
| `(hand-result ((hand . n) (bidder . <seat>) (bid . n) (made . #t) (delta . n) (evens . n) (odds . n) (target . n) (hands-won . …)))` | The match. `delta` is what the bidder's team gained or lost |
| `(match-over ((winner . evens) (evens . n) (odds . n) (hands . n) (hands-won . …)))` | The match |
| `(game-aborted <name>)` | The match, when it closes without a winner |
| `(player-disconnected <email> <seconds>)`, `(player-reconnected <email>)` | The table or match. The seconds are how long the seat is kept |
| `(seat-abandoned <seat> <email>)`, `(seat-replaced <seat> <email> <emails>)` | The match: a vote opens, and what closes it. Online there is no vote, only `seat-replaced` |
| `(emote-played <seat> <id>)` | The match |
| `(game-snapshot <fields>)` | A player whose trump the server chose, when their app is older than protocol 3. Otherwise it answers `rejoin` |

A snapshot's fields are `room`, `members`, `your-seat`, `hand-number`, `evens`, `odds`, `target`, `hands-won`, `stage`
(`bidding`, `choosing-trump`, `playing`, `between-hands`), `high-bid`, `bid-result`, `trump` (`#f` unless it is shown or
the player's own), `trump-exposed`, `your-hand`, `trick-leader`, `trick`, `points`, `tricks`, `last-result`, `awaiting` (a
seat), `turn-ends-in`, `next-hand-in`, `vote` and `request` (what this player is being asked, as it was sent). Clients
ignore a field they don't know, so adding one is safe.

#### Protocol versions

`client-hello` carries the version a client speaks. The website and Android 0.8 send 3, Android 0.3 to 0.7 sent 2, and
Android 0.1 and 0.2 and the website before 3 sent 1. The server uses it for this alone:
- below `MIN-CLIENT-PROTOCOL` (1) the answer is `update-required`. Raise that only when a change would break the apps
  already installed. Above 1 it also turns away tabs of the old website that are still open;
- Android below 2 isn't timed;
- below 3, a client is sent a snapshot to learn the trump the server chose for it.

#### In more detail

- Table names are unique among open tables and running matches. When `make-room` asks for one that's taken, the
  host is sent `(table-name "<name> (2)")` before `room-created`. Apps that don't know this message still work:
  `name-table` takes the name they asked for as their own table's, and a link with that name opens the table
  when no other has it.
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
- Play online: `(find-match <email>)` → pushed `(search-status …)` (the reply frame is a bare `searching` ack), `(error already-in-match)`, `(error already-searching)` or `(error user-not-connected)`; `(cancel-search <email>)` → `search-cancelled`, or `not-searching` when it came too late and the match goes on (the apps ignore the seat they are given after `search-cancelled`); `(play-bots-now <email>)` → `match-starting` (or `not-searching` once the group has gone)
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
  - Whoever leaves an online match is free at once, before the bot for their seat has connected, and `rejoin` then
    answers `(no-running-game)`.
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
  what was done for it.
- `(diagnostics "<json>")` from the Android app goes to the `reports` table, kept 30 days, and is never
  logged whole. It needs no user. See `android/README.md`, "Diagnostics".
