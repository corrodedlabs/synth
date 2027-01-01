# Reminders and bulk notifications: plan

Written 1 January 2027. Status: **built on `feat/players-online`, not yet live:** sending by hand, the
weekend reminder and the app's part. Not built: the "Players online" and "We miss you" messages, and the comparison
group under "Does it work?". Both wait until there are enough players.

## Short summary

- **It's possible.** Sending, tokens, local hours and removing dead phones exist. New: choosing who gets a message,
  limits for reminders, a way for you to send, a schedule, and a second notification switch in the app.
- **You get two things:** a command to send a message to a group now, and reminders the server sends by itself.
- **Android only.** The website can't receive these.
- **The audience starts at zero.** Only phones with the new Android version and notifications allowed can get one. About
  49 players opened the game in a week (December 2026), on web and Android together. So asking for permission at a good
  moment matters as much as the sending.
- **Best use: bring people in at the same time.** With few players, a nudge to one person leads to an empty list. One
  "game night" message to everyone at the same hour gives them each other to play with.

## The messages

| Name | Sent to | When | Text (draft) |
|---|---|---|---|
| Weekend | Played in the last 30 days, not since Friday 18:00 | Sunday 18:00, their time | **No 28 this weekend?** There's still time for a hand or two. |
| Players online | Played in the last 14 days, not here now | At least 3 real players are free, 17:00–21:00 their time, at most one round a day | **3 players are online** Join them for a quick game of 28. |
| We miss you | Last played 7 to 30 days ago | 19:00 their time, once per absence | **Your seat is waiting** Fancy a hand of 28? |
| Game night | Anyone who allows reminders | You choose | **Game night, 9 pm** Players are gathering for 28. |
| Your own | The group you choose | You choose | Your words |

"Players online" counts real, free people at the moment of sending, never bots. If it's untrue when they open the game,
they stop trusting it. Start with **Weekend** and **Game night**; switch on the others when there are enough players.

## Limits, so people don't turn it all off

The server applies these to every message, yours included:

- **One reminder in 3 days, and two in 7 days,** per player. Invites keep their own limit of 3 a day.
- **Only 10:00 to 21:00, their time.** Invites may come until 23:00.
- **Stops after 3 in a row that don't bring them back,** until they open the game themselves.
- **Never to someone who is in the game,** or whose app is open.
- **Separate switch.** A "Reminders" kind in Android's notification settings, beside "Invites to play". Turning it off
  leaves invites on.

## How you send one

```sh
./notify.sh --to lapsed-7-30 --title "Your seat is waiting" --body "Fancy a hand of 28?"          # counts, sends nothing
./notify.sh --to name:Antash --title "Your seat is waiting" --body "Fancy a hand of 28?" --send   # one player, whatever the limits
./notify.sh --to lapsed-7-30 --title "Your seat is waiting" --body "Fancy a hand of 28?" --send   # the whole group
./notify.sh --stop                                                                               # stops all reminders
./notify.sh --results                                                                            # sent, came back
```

Without `--send` it only says how many would get it, and how many are held back by each limit. Groups: `all`,
`active-7`, `lapsed-7-30`, `not-this-weekend`, or one player by name.

**Where the API lives.** A small HTTP API inside the game server, on a second port that isn't open to the internet.
`notify.sh` reaches it through `fly proxy`, so only someone logged in to the Fly account can use it, and there is no new
password to leak. Ruled out:

- *A public address with an admin key.* It works from anywhere, but a leaked key could message every player. It can be
  added later if another program has to send.
- *A separate program on the server.* The machine has 512 MB and the game uses about 320 MB, so it could run out.
- *Firebase's own message page.* It needs no code and is fine for a one-off to everyone. But it doesn't know who has
  played lately, and skips all the limits above.

## What changes

| Part | Change |
|---|---|
| `storage.rkt` | Groups from `standings_events` and `directory`. New tables: messages sent, and when each player last got one and how many went unanswered. Whether a phone allows reminders, beside its token |
| `push.rkt` | Takes the kind (invite or reminder) and its channel, sends reminders at normal priority, and lets invites go first. Today it drops what is over 200 waiting, so a bulk send has to feed it slowly |
| New `reminders.rkt` | The limits, the schedule and the private API. Its thread runs under `*game-custodian*`. What was sent is in the database, so a restart never sends twice |
| `fly.toml`, `Dockerfile` | The new file in the image. The private port is **not** listed as a public service |
| Android | The "Reminders" channel; telling the server whether it's on; a tap opens the start screen with the invite list up |
| Permission | Today it's asked at the first invite. Also ask after the first finished match, for those not asked yet |
| Privacy policy | It says the token is for invites only. Add reminders, what they're based on (when you last played), and how to turn them off |
| Tests | Groups, each limit, time zones, no double send after a restart, the port is closed from outside, and a real one to an emulator |

An app too old to have the Reminders channel is never sent one.

## Does it work?

For each message: how many were sent, and how many of those players opened the game within 24 hours. Totals only.
Coming back may not be because of the message, so one in five of the group is left out at random and compared, once a
group has more than about 100 players; below that the difference would be chance. Stop a message that brings back
nobody in 4 weeks.

## Order

1. **Automatic restart for the live server.** It froze for over 2 hours on 1 January 2027. Don't invite a crowd to it first.
2. **Android part, before the next release:** channel, switch, permission, privacy policy. Left out, reminders would
   wait for another app release.
3. **Server part:** groups, limits, `notify.sh`. Try it on your own phone.
4. **Release** `feat/players-online` with both, and set the Firebase secret.
5. **First Game night** by hand, once about 20 phones allow reminders.
6. **Weekend reminder** on a schedule. The others later, one at a time.

## Decisions for you

1. **Are reminders on for everyone who allows notifications?** Recommended: yes, with the separate switch. Off by default
   is stricter, but almost nobody would turn them on.
2. **Are the limits right?** Recommended: as above. Loosen them only if results are good.
3. **Which first?** Recommended: Game night and Weekend.
4. **English only to start?** Recommended: yes. The app is in English, and the server doesn't know a player's language.
