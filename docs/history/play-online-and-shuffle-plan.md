# Plan: a shuffle that keeps a pattern, and Play online

Status: agreed, building · Last updated: 2026-12-07

Two changes, agreed in discussion:

1. **Shuffle like a person.** From the second hand of a match on, the deck is the last hand's
   tricks gathered up, given a quick hand shuffle and a cut, then dealt four at a time. Hands come
   out a little lumpier, as at a real table.
2. **Play online.** The start screen offers **Play online** and **Play with friends** (plus the
   smaller "Learn in 1 hand"). Play online finds other people searching right now; bots fill any
   seats left when the server decides the wait is over.

Nothing is pushed to `master` until the user says so. Each part gets its own branch and PR.

## Decisions

| Question | Decision |
|---|---|
| How cards are dealt | Four at a time (one packet of four per player), twice a hand |
| The cut | Automatic for now (no player gesture) |
| Shuffle model | 2 overhand shuffles + a cut (`+casual-shuffles+` in `game.rkt`, tunable) |
| First hand of a match | A fully random deck, like a new pack |
| Two humans found online | They sit as **partners** (seats 0 and 2); bots are the other team |
| Online match length | **Quick only** (first to 2) |
| Private tables | Keep Quick / Classic choice, link and code, fill seats with bots |
| Search wait | **The server decides**, from who is searching right now (below) |
| Joining a running match | **Never.** An online match is fixed once it starts |
| A stranger leaves an online match | A bot takes the seat at once; no "replace or close?" vote |
| Public list of open tables | Removed from the start screen; Play online replaces it |

## Why overhand, not riffle (measured)

Average longest suit in an eight-card hand dealt four at a time, from a deck gathered from
tricks that followed suit (4,000 trials each):

| Deck | Longest suit |
|---|---|
| Random (today) | 3.32 |
| Gathered, no shuffle | 4.54 |
| Gathered, 2 riffles + cut | 3.34 (as random) |
| Gathered, 1 overhand + cut | 3.81 |
| Gathered, 2 overhand + cut | **3.63** (chosen) |
| Gathered, 3 overhand + cut | 3.53 |

Riffles interleave two halves, so with packet dealing two riffles already erase the pattern.
Overhand shuffles move small packets whole, which is what keeps runs at a real table.

## Part 1: shuffle (server only)

Already in `game.rkt` (branch `feat/realistic-shuffle`): `overhand-shuffle`, `riffle-shuffle`,
`cut-deck`, `casual-shuffle`, `gather-tricks`, `deal-packets`, `valid-deck?`, with tests.

Still to do, in `server.rkt`:

- `match-state` gains `won-tricks` (list of `(winner-seat . cards)` in the order won) and
  `next-deck` (`#f` → use `fresh-deck`).
- `note-play!` appends a finished trick to `won-tricks`.
- `play-one-hand`: deck = `(casual-shuffle next-deck)` if there is one, else `(fresh-deck)`. After
  the last trick, `next-deck` ← `(gather-tricks won-tricks)`.
- `distribute-cards-to-players` deals with `deal-packets`, starting from the first bidder.
- The live snapshot (`live-snapshot` / `restore-live-matches!`) saves and restores `next-deck`, so a
  crash or deploy still deals from the gathered deck. A restored deck that fails `valid-deck?`
  falls back to `fresh-deck`.
- Bots (`client.rkt`) must not use deck order to guess hands.
- Update `docs/agents/architecture-backend.md` (game.rkt and run-match descriptions).

## Part 2: Play online

### Protocol (s-expressions, as everywhere else)

Client → server:

| Message | Meaning | Reply |
|---|---|---|
| `(find-match <email>)` | Start searching. The user must be connected (`connect-user`) and not seated in a running match | `(search-status …)`, or `(error already-in-match)` / `(error already-searching)` |
| `(cancel-search <email>)` | Stop searching | `search-cancelled` |
| `(play-bots-now <email>)` | Stop waiting: fill the searcher's group with bots and start now | the match starts |

Server → client, pushed to everyone in a forming group whenever it changes:

```
(search-status ((found . <humans in the group, including you>)
                (names . (<display names of the humans found>))
                (seconds-left . <whole seconds until bots fill the table>)))
```

When the group is complete (4 humans) or the wait ends, the server makes an internal room,
seats the humans (first two as partners, seats 0 and 2, then 1 and 3), fills the rest with bots
and starts the match exactly as `start-game` does today: `(room-members <room> <emails> 2)`,
then the deal. From there the protocol is unchanged.

A searcher whose socket closes is dropped from the group (logged as `disconnected`).

As built, a few details differ from the table above:

- `find-match` replies with a bare `searching` ack; the first `search-status` is a separate push
  (so a fourth searcher's reply can't land after `room-members`).
- `names` lists every human in the group, the receiver included, in search order.
- `members` carries the same people's member ids in the same order, so the search screen gives each
  avatar the colour it will have at the table. Older clients ignore it.
- `play-bots-now` answers `match-starting` (or `not-searching` if the group already started);
  `cancel-search` always answers `search-cancelled`; `find-match` before `connect-user` gets
  `(error user-not-connected)`.
- In an online match a leaver's seat produces only `seat-replaced`, never `seat-abandoned`.
- The search log has one more column, `found_ms_left`: the least time left on the clock when
  another human joined. It is what tells us whether a longer wait would have found more people.
- The wait constants can be overridden with env vars: `SEARCH-WAIT-ALONE`, `SEARCH-WAIT-RECENT`,
  `SEARCH-RECENT-WINDOW`, `SEARCH-WAIT-JOINED`, `SEARCH-WAIT-CAP`.

### How the server decides the wait

One forming group at a time (Quick only, so there is one pool). Constants live together in
`server.rkt` so they are easy to tune:

| Situation | Wait until bots fill |
|---|---|
| First searcher, and nobody else searched in the last 5 minutes | 5 s |
| First searcher, someone searched in the last 5 minutes | 10 s |
| A second (or third) human joins the group | extend to at least 15 s from that moment |
| Hard cap | 30 s from the first searcher's start |
| Four humans | start at once |

"Play with bots now" is available from the first second; pressing it starts the group now (every
human in the group goes in, with bots in the empty seats).

### Online matches vs private tables

- An online match is marked `online` (e.g. a field on the room/match, or a set of online room
  names). In an online match a lost seat (grace expired, or `leave-game`) goes straight to
  `convert-to-bot!` without the `seat-abandoned` gate. The last human leaving still closes it.
- Online matches are never listed in `active-rooms`, and nobody can `join-room` them.
- Private tables (`make-room` / `join-room` / `add-bot-to-room` / `start-game`) are unchanged.

### Search log (so we know when to change the wait)

- `storage.rkt`: new table `searches (id, started_at, waited_ms, humans_found, outcome)`.
  `outcome` ∈ `full` (4 humans), `filled-with-bots`, `bots-now`, `cancelled`, `disconnected`.
  **No email, name or player id.** Rows kept 30 days, like reports.
- `searches.rkt`: a report script, run with
  `fly ssh console -a twenty-eight-game -C "sh /app/rows.sh searches 7" | racket searches.rkt`: per day, searches,
  share that found at least one other human, median wait, share that pressed bots-now early, and
  how many found someone in the last 5 s of their wait.
- Check `app/public/privacy/index.html`; if it lists what the server stores, add a line.
- Add the command to the "Logs, diagnostics and crashes" table in `CLAUDE.md`.

**When to change the wait:** raise it when a real share (over ~20%) of searches find someone in the
last few seconds of the wait; lower it when many people press "bots now" before the wait ends.
Rough odds that someone else searches within ±10 s: 10 searches/hour ≈ 5%, 30 ≈ 15%, 100 ≈ 40%.

### Frontend

- Start screen: **Play online** (primary), **Play with friends**, and a smaller **Learn in 1 hand**.
  Remove "Play with bots" and the open-tables list. The Quick / Classic choice moves into the
  Play with friends flow.
- Search screen: four seats (you, people found, empty), the seconds left, **Play with bots now**
  and **Cancel**. Driven only by `search-status`; the client keeps no timer of its own beyond
  counting down between messages.
- Codecs for the new messages in `app/src/net/protocol.ts`, with tests.
- Browser tests: switch `play-game.mjs` (and anything that pressed "Play with bots") to Play online
  → Play with bots now; adapt or retire `test-multi-tables.mjs` (room browser); add
  `test-play-online.mjs`: two pages search together, end up partners (seats 0 and 2) with two bots.

### Later (not in this round)

- "Rematch, same table" at the end of a private match.
- Showing the dealer and a player-chosen cut.

## Parallel work

| Stream | Who | Files | Branch |
|---|---|---|---|
| A. Shuffle into the match loop | main session | `server.rkt` (match-state, play-one-hand, snapshot), `game.rkt`, backend doc | `feat/realistic-shuffle` |
| B. Matchmaking server + search log | sub-agent, own worktree | `server.rkt` (new search module, dispatch, online auto-replace), `storage.rkt`, `searches.rkt`, `tests.rkt`, privacy page, `CLAUDE.md` | `feat/play-online-server` |
| C. Start screen, search screen, codecs, browser tests | sub-agent, own worktree | `app/` only | `feat/play-online-client` |

Every stream branches from `master`. The unpushed demo branch (`feat/table-presence-clarity-demo`)
may never ship, so nothing here builds on it; whoever merges it later resolves the conflicts.

A and B both touch `server.rkt` but different parts (match loop vs. dispatch, rooms and the
abandonment gate), so they merge cleanly. C codes against the protocol above and is checked
against B once both are done. Merge order: A, then B, then C. End-to-end browser tests run after
B and C are together.
