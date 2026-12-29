# Players online and invites: plan

Written 30 December 2026. Status: **built on `feat/players-online`, not yet live.** Firebase still has to be set up for
notifications (`deployment.md`, "Invite notifications").

**Design:** open [`reports/players-online-2026-12-30/index.html`](reports/players-online-2026-12-30/index.html)
in a browser. The first phone is clickable.

## Short summary

- **It's possible, and most of it exists.** The uncommitted work on `feat/players-and-invites` already has the server
  side, the website and Android: who is online, when others were last here, invites, and a switch to turn them off.
- **It was rebuilt on `master`.** That branch had fallen 226 commits behind, and its server trusted the email in a
  message, so anyone could have sent invites as somebody else.
- **It should help.** Of 153 Play online searches, 93 (61%) had another search within 15 minutes, yet almost none met
  another person. Some of those are repeat searches or our own tests.
- **It won't be enough alone.** 49 players opened the game in the last 7 days, so often nobody else will be online.
  Invites that wait for people, and notifications, matter more than the online list itself.

## The design

The players screen is your table. Online players are cards, and inviting one deals the card to an empty seat. The
brush ring round the seat runs down for the 45 seconds the invite lasts.

| Start screen | Who's here | Invite sent |
|---|---|---|
| ![Start screen with a 3 players online button](reports/players-online-2026-12-30/shots/home.png) | ![Players as cards under an empty table](reports/players-online-2026-12-30/shots/room.png) | ![One player seated and one asked](reports/players-online-2026-12-30/shots/asked.png) |

| Invite received | Invite left for later | Nobody online |
|---|---|---|
| ![An invite as a card with Sit down and Not now](reports/players-online-2026-12-30/shots/call.png) | ![Rohan wanted to play, 2 hours ago](reports/players-online-2026-12-30/shots/away.png) | ![Share on WhatsApp and leave an invite](reports/players-online-2026-12-30/shots/quiet.png) |

Desktop, and phones on their side:

![The table on the left and the players on the right](reports/players-online-2026-12-30/shots/wide.png)

It reuses the game's brush rings, dashed cards, red buttons, colours and Cormorant Garamond. The version on the branch
is a plain list in a system font.

## How it works

1. While the start screen is open, the app stays connected, so the server knows who is online. In the background it
   disconnects, and the time is saved as "last here".
2. **Free players** get an Invite button. **Busy players** show "In a match". **Everyone else** shows how long ago they
   were here.
3. Inviting opens a table for you, if you have none, and sends the invite. It lasts 45 seconds.
4. The other player taps **Sit down** and joins. If the table fills or closes first, the invite goes away.
5. **Leave invite** is for people who are away. They see it the next time they open the game, and can invite you back.

6. If they have the Android app with notifications on, their phone tells them too. A tap brings them to your table if
   you are still waiting at it.

## What is built

| Part | Where |
|---|---|
| Who is here, last here, invites, left invites, blocking, limits | `server.rkt`, `storage.rkt` |
| Notifications: 3 a day for each phone, none from 23:00 to 08:00 | `push.rkt` |
| Website: the design above. Invites on cards only, no browser notifications | `app/src/ui/PlayersScreen.ts` |
| Android: the same screens, and notifications | `Players.kt`, `PlayersScreen.kt`, `InvitePush.kt` |
| Privacy policy | `app/public/privacy/index.html` |

Players on older Android versions show as away, because those versions don't say when they are on screen.

## Risks

| Risk | What we do |
|---|---|
| The list looks empty | Show recent players and WhatsApp sharing. Never show bots as people |
| Existing players never agreed to be listed (71 have names saved) | List a player only after they open the new version, and tell them once, with a switch to hide |
| Rude names or pestering | Block, invite limits, and later a word filter on names. Check Google Play's rules on user content before release |
| Being watched | Rough times only ("18 min ago", "2 days ago"), and nobody listed after 14 days away |

## How we'll know it works

| Measure | Now | Goal after two weeks |
|---|---|---|
| Play online searches that found a person | 2 of the first 129 | 1 in 10 |
| Invites that led to a shared match | None yet | 1 in 5 |
| Players who came back on another day | 18 of 115 | 1 in 4 |

The goals are starting guesses. Count invites with no names or player IDs, like the search figures.

## Decisions, 30 December 2026

1. **People are listed by default**, with a one-time notice and a switch to hide.
2. **Everyone can see everyone**, for now.
3. **Left invites and notifications are in the first release**: a card when the player opens the game, and a push
   notification while they are away.
