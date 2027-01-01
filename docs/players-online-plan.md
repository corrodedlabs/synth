# Players online and invites: plan

Written 30 December 2026. Status: **built on `feat/players-online`, not yet live.** Firebase still has to be set up for
notifications (`deployment.md`, "Invite notifications").

**Design:** [`reports/players-online-built-2026-12-30.html`](reports/players-online-built-2026-12-30.html), with screenshots.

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

The first design, with brush rings and dealt cards, was built and then dropped as hard to use. What is built now is
plain: your side and the other side at the top, one list of players with an Invite button each, and one button at the
foot. That is the website. On Android there is no separate screen: **Invite list** on the start screen brings up a shelf
of people, and **Invite** brings one to a seat at the table drawn above it. It was picked from four designs (A in
[`reports/android-invite-options-2026-12-30.html`](reports/android-invite-options-2026-12-30.html)). Screenshots: [`reports/players-online-built-2026-12-30.html`](reports/players-online-built-2026-12-30.html).

## How it works

1. While the start screen is open, the app stays connected, so the server knows who is online. In the background it
   disconnects, and the time is saved as "last here".
2. **Free players** get an Invite button. **Busy players** show what they are doing, such as playing. **Everyone else** shows
   how long ago they were here, up to 2 days. On Android a tick and "Sent" take the button's place once an invite is out;
   the seat at the table stays empty until they sit down.
3. Inviting opens a table for you, if you have none, and sends the invite. It lasts 45 seconds.
4. The other player taps **Join**. The first to come is your partner; **Make partner** on anyone else swaps the two. The host can **Remove** anyone too. In the app both are on a shelf that a tap on the player brings up. If the table fills or closes first, the invite goes away.
5. **Invite** works for people who are away too. They see it the next time they open the game, and can invite you back.

6. If they have the Android app with notifications on, their phone tells them too. A tap brings them to your table if
   you are still waiting at it.

## What is built

| Part | Where |
|---|---|
| Who is here, last here, invites, left invites, blocking, limits | `server.rkt`, `storage.rkt` |
| Notifications: 3 a day for each phone, none from 23:00 to 08:00 | `push.rkt` |
| Website. Invites show in the game only, no browser notifications | `app/src/ui/PlayersScreen.ts` |
| Android: the invite list on the start screen, and notifications | `Players.kt`, `HomePlayers.kt`, `InvitePush.kt` |
| Privacy policy | `app/public/privacy/index.html` |

Players on older Android versions show as away, because those versions don't say when they are on screen.

## Risks

| Risk | What we do |
|---|---|
| The list looks empty | Show recent players and WhatsApp sharing. Never show bots as people |
| Existing players never agreed to be listed (71 have names saved) | List a player only after they open the new version. The privacy policy says so; there is no switch to hide |
| Rude names or pestering | Invite limits, and Block in the Android app (the shelf that a tap on a player brings up). There is no unblock, and no block button on the website. No way to report a player either: players can't write to each other, only choose a name. Add one along with any chat. Later a word filter on names |
| Being watched | Rough times only ("18 min ago", "2 days ago"), and nobody listed after 3 days away |

## How we'll know it works

| Measure | Now | Goal after two weeks |
|---|---|---|
| Play online searches that found a person | 2 of the first 129 | 1 in 10 |
| Invites that led to a shared match | None yet | 1 in 5 |
| Players who came back on another day | 18 of 115 | 1 in 4 |

The goals are starting guesses. Count invites with no names or player IDs, like the search figures.

## Decisions, 30 December 2026

1. **People are listed by default.** The one-time notice, the switch to hide and "Stop invites from" were taken out
   again the same day, to keep the screens simple.
2. **Everyone can see everyone**, for now.
3. **Left invites and notifications are in the first release**: a card when the player opens the game, and a push
   notification while they are away.
