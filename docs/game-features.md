# Twenty-Eight (28): what the game does

A browser and Android game of 28 for four players, on one Racket server. The server holds every rule; the website
and the app show the table and send what the player does. This page lists the features and the known limits. How
they work is in [`agents/architecture-backend.md`](agents/architecture-backend.md),
[`agents/architecture-frontend.md`](agents/architecture-frontend.md) and [`../android/README.md`](../android/README.md).

## Getting to a table

- **Play online** looks for other players for 5 to 30 seconds, then fills the empty seats with bots. The first two
  players found are partners. "Play with bots now" doesn't wait.
- **Play with friends** opens a table, Quick (first to 2) or Classic (first to 6). The host shares an invite link, adds
  or removes bots and players, and starts the match once four seats are taken.
- **An invite link** opens the app or the website, and says so when the table is full, playing, finished or closed.
- **Names** can be in any script, up to 20 characters. No account is needed.

## At the table

- **A hand:** four cards, the auction from 16, a hidden trump, four more cards, then eight tricks. A player who can't
  follow suit may ask for the trump.
- **A match:** a made bid is worth +1, or +2 from 20; a failed one costs the same. A team wins at the target and loses
  at minus the target.
- **Time limits:** 45 seconds to bid and to choose the trump, 30 for a card, 60 before the next hand. After that the
  server passes, chooses or plays, and says so.
- **Your hand** can be sorted, or arranged by hand. Cards are played with a tap, a click or a drag.
- **Reactions**, sound, speed and Reduce motion are in the menu or beside the hand.
- **By keyboard and screen reader:** the website can be played without a mouse, and both the website and the app give
  the table in words.
- **Standings** for the week and for all time. The rules are in the game, and at `/rules` in English, Hindi and
  Malayalam.

## When something goes wrong

- **A dropped connection or a reload:** the player's seat is held for 45 seconds in a match and 5 minutes at a waiting
  table. The others see who is away, and the player comes back to the same table.
- **A friend who doesn't return:** the others vote to go on with a bot or to end the match. In Play online a bot takes
  the seat at once.
- **A match against bots only** is paused for 6 hours and can be picked up again, from the start of the hand that was being played.
- **A restart of the server** puts matches back, also from the start of the hand.
- **The game open twice:** the older copy stops and offers "Play here".

## Known limits

- One server on one machine holds every table, so a release interrupts matches for a moment.
- A player is a secret kept on the device, not an account. Someone who clears the browser or the app, or changes
  device, starts again as a new player.
- Whoever leaves a match for good isn't told how it ended.
- The time limits are the same for everyone, which can be short for someone listening to the table.
- Apps already installed show names that aren't in plain English letters as "player" until they are updated.
