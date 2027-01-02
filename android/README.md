# 28 on Android

The app has two halves. Kotlin holds the session, networking and menus. C17 draws the table through
the Apsis engine (the `apsis` submodule, a private repo). The server still holds every rule.

| Folder | What's there |
|---|---|
| `android/core` | The web client's protocol, reducer and session, in plain Kotlin |
| `android/app` | The activity, Compose screens, WebSocket client and saved identity |
| `native` | The table: card layout, animation, sound and the JNI bridge. Also runs on desktop. |
| `app/test-data` | Protocol cases that both the web and Kotlin tests read |

## Building

You need Android SDK platform 36, NDK 27.1.12297006 and CMake 3.22.1, Java 21, and read access to Apsis.

```sh
git submodule update --init apsis
cd android
./gradlew :core:test              # the game core, no device needed
./gradlew :app:testDebugUnitTest  # the connection, what the phone remembers, Back, and where the prompts and popovers go; no device either
./gradlew installDebug            # arm64 phones
./gradlew installDebug -Psynth.abis=x86_64   # an x86_64 emulator
```

A phone with the Play Store's app refuses a debug build over it. This installs one beside it, called **28 Test**, on a
server on this computer. It works while the phone is connected to adb:

```sh
adb reverse tcp:8095 tcp:8095
./gradlew installDebug -Psynth.testServer=ws://127.0.0.1:8095/test
```

The table alone, on desktop (needs `glslc`):

```sh
cmake -S native -B build/native -G Ninja
cmake --build build/native && ctest --test-dir build/native
build/native/synth_table --demo
```

The native table takes the commands listed in `native/src/table.h`. While the app is off screen the table stands
still and gets none: on the way back `GameController.tableBack` sends it everything as it is now. With Reduced
motion on, or the phone's own "Remove animations", cards go straight to their places (`motion 0`). Rerun `app/scripts/bake-atlas.mjs`
when the card art changes. The atlas's card back gets a printed frame the web's back doesn't have (an ink
line, a red one and a suit in each corner), because the table draws backs small and flat. Each back is drawn
over a darker copy a little larger and nearer the player, so a pile shows its edges. The dealer's deck is
`DECK_SCALE` × a played card; where it would crowd a seat on a narrow phone, `choose_inward` shrinks it a
little (`deck_fit`) and `test_shuffle` checks that it stays clear at every size. The copied Java in `org/libsdl/app` must match the SDL version Apsis pins.

## The bids and the trump cards

`promptRoom` (`ui/PromptRoom.kt`) works out where they go from where the table draws the seats and the hand: between
the side seats on a wide screen, and otherwise between the side seats' names and the hand. Where that leaves too
little room, the side seats move up during the auction, and beside the partner in a split-screen window. Nothing else
may set a size or a place for them. `PromptRoomTest` checks every size, with seats copied from the native table: update
them when `table_layout` changes.

The arrange panel and the reactions open right over their buttons. They move only where they would cover a card's number
and suit, a prompt or, if possible, a player (`popoverSpot`, `ui/PopoverSpot.kt`): on a phone on its side and in the
smallest split screens. A new prompt that may wait while one is open says where it is with
`keptClear`. `PopoverSpotTest` checks it, with its numbers from the native table too.

## The table on a phone on its side

`table_layout`'s `short_landscape` branch brings the four played cards together in the middle, as the website's copy of
the layout (`TableLayout.ts`) does. Both side seats move in by the larger of the left and right cutouts,
so the camera hole makes no difference between the two sides (the `cutout` command). At every size `fit_trick` keeps the
others' cards off a band just above a raised card of the hand (`raised_top`): there go **Reveal trump**, the play hints
and, a little lower, the vote on a player who left. Only our own played card lies there. `test_sideways_trick` checks it.

## Testing

`app/scripts/test-android-players.mjs` checks inviting people the same way: Invite list and a tap on somebody there, invites both
ways, an invite left while the app is in the background, changing partners, and a start with bots. At four screen sizes it
measures that no seat, card, button or shelf lies over another. It clears the app's data on that device.

`app/scripts/test-android-match.mjs` plays a whole match between the app and a browser through a real
server, with real taps, including a dropped socket and a trip to the background. With `SCENARIO=online`
the two meet through Play online instead and play as partners. At the end it gives the phone's screen six sizes, some
short, and checks that the result shows both its buttons at each. Its header shows how to run it.

An emulator proves behaviour and not speed: it draws with a software GPU. It needs a software GPU flag,
`-gpu swiftshader_indirect`, because `-gpu host` crashed at startup with `-no-window`. Timing belongs
on a real phone, with `adb shell setprop debug.apsis.validation 0`, since debug builds run with
validation on.

## Phones without Vulkan 1.3

The table runs on Vulkan 1.3, and on 1.1 and 1.2 phones that have buffer addresses and scalar layouts,
through Apsis's fallback (`allow_vulkan_1_1` in `native/src/main.c`; the shaders build for `vulkan1.1`). The
fallback swaps dynamic rendering and synchronization2 for the original render passes and barriers. Bindless
textures (descriptor indexing) are optional: many Adreno 6xx and Mali-G76 phones lack them, and there Apsis
keeps a plain 32-slot texture table (`textures` in `native/src/main.c`). The manifest asks for Vulkan 1.1,
and Play can't tell which of those phones have the two features, so the app checks at launch:

- `GameActivity.onCreate` calls `TableBridge.gpuProblem()` before SDL starts. It runs Apsis's
  `gpu_check_support` with the table's own GPU settings (`native/src/gpu_desc.h`).
- A phone that fails sees "This phone can't run the table yet", the reason in small text, and **Play in
  browser**. That opens 28.corrodedlabs.com in a Custom Tab, at the invited table when an invite link opened the
  app. SDL never starts, so nothing touches the GPU. The reason goes to logcat under `synth`, and nowhere else.

To test either way:

| Switch | What it does |
|---|---|
| `adb shell setprop debug.apsis.force_legacy 1` | A 1.3 phone takes the fallback, as if it were 1.1. A driver that has the features only as 1.2 ones, as the emulator's does, runs it at 1.2. |
| `adb shell setprop debug.apsis.force_no_indexing 1` | The phone is treated as lacking descriptor indexing, and the table uses the plain texture table. With `force_legacy` too, this is how an Adreno 620 or Mali-G76 phone runs. |
| `adb shell setprop debug.apsis.force_stale_size 1` | For the first 3 seconds the engine hears the surface's size turned sideways, as an older Android can report it (seen on a Redmi Note 8 Pro). The table must follow the window all the same, and logs `drawing for the window`. |
| `adb shell setprop debug.synth.force_unsupported 1` | In debug builds, any phone gets the "can't run the table" screen |
| `APSIS_FORCE_LEGACY=1 build/native/synth_table --demo` | The fallback on desktop. Add `APSIS_FORCE_NO_INDEXING=1` for the plain texture table. |

Set them back to 0 afterwards. The emulator images for Android 13 and older can't run the table on either
path: their GPU claims Vulkan 1.3 without its features, so the check sends them to the browser. Use Android
14 or later. `logcat -s apsis` shows which path a run took, on the `GPU path:` line.

## Who is online, and invites

`core/Players.kt` decides what shows, as `app/src/ui/PlayersScreen.ts` does on the web, and `ui/HomePlayers.kt` draws it.
The app has no players screen as the website does. **Invite list** on the start screen slides a shelf of people up from
the bottom, and **Invite** there asks one to a seat at the table drawn above it. The shelf takes its room from the menu
and never lies over it (`WithInviteShelf`). A tick
and "Sent" show on whoever has been asked, and the seat stays empty until they come. The start screen stays up while that table fills (`PlayersView.open`), and the table is closed
again if nobody comes. A table opened with Play with friends has the same button and shelf on its own screen.
The app is "here" while it is on screen (`GameController.looking`).

An invite that comes while the app is closed is a notification (`InvitePush.kt`), carried by Firebase. That needs
`android/app/google-services.json`, which only the Firebase project's owner can get (`docs/deployment.md`). Without the
file the app builds and runs, without notifications. Android's question comes once, when the player first invites
somebody or goes home from their first match; after that the switches are in Android's settings: one for invites and
one for reminders (`reminders.rkt` on the server). A tapped reminder opens the invite list (`--es kind reminder`). To see what a tapped notification does,
without Firebase:
`adb shell am start -n com.respawnfi.twentyeight/dev.synth.app.GameActivity --es kind invite --es table "NAME"`.

## Diagnostics

The app sends a short JSON report to the game server, so problems on phones we don't have can be fixed. A
report holds the phone, its display, window and insets, the app's settings, and the table's own snapshot
from `native/src/diagnostics.h`: the GPU and its path, the swapchain, window and view sizes, the frame
rate, the last 12 taps with what each one hit, and the last 16 touches, including those the platform didn't
count as taps and why (moved too far, or held too long). `Diagnostics.kt` sends one 20 seconds after the table
starts, after each hand, and when the app goes to the background, at most once a minute. The "can't run
the table" screen sends one with the reason. No player ID or name goes in, and each report has a random
ID. Players turn reports off in the in-game menu (Diagnostics). The privacy policy
(`app/public/privacy/index.html`) lists what a report holds, so change the two together.

Reports go as `(diagnostics "<json>")` on a connection of their own. The server keeps them in SQLite for 30
days (`save-report!` in `storage.rkt`) and never logs one whole. To read the newest 20:

```sh
fly ssh console -a twenty-eight-game -C "sh /app/rows.sh reports 20"
```

`synth_table --diagnostics` prints the table's snapshot on desktop. To see the app's reports without the
real server, run any WebSocket listener and start a debug build with
`adb shell am start -n com.respawnfi.twentyeight/dev.synth.app.GameActivity --es server ws://10.0.2.2:<port>`.

## Crash reports

Crashes, freezes and errors go to Sentry (`CrashReports.kt`), and in 1 start in 10 how long the app took to start
(`traces.sample-rate` in the manifest), in release builds only and only while Diagnostics is on. The manifest turns off Sentry's own start; `SynthApp.onCreate` starts it, and the Diagnostics switch stops
it at once and deletes what was waiting to go. No player ID or name goes in: `scrubPlayers` in `android/core`
cuts them out of every text. Sentry's install ID is deleted at each launch and stripped from errors and traces,
so nothing ties one run of the app to another.

When the graphics driver fails, Apsis's `nm_fatal` logs why and calls `abort()`, so it counts as a crash, and
Play shows the message with it. Release bundles carry the native libraries' function names for Play
(`debugSymbolLevel`, checked by the workflow). To see how a phone records one, in a debug build:
`adb shell am broadcast -n com.respawnfi.twentyeight/dev.synth.app.DebugBridge --es cmd fatal`, then
`adb logcat -b crash -d`.

## Links into the app

The app claims every link on the two web hosts, since Android can't tell an invite (`/?join=ROOM`) from a page
by its query. `readAppLink` in `android/core` sorts them: an invite, `synth28://join/ROOM` included, is offered
on the start screen, and any other page goes to the browser by name, so it can't come back here. In the middle
of a game an invite only shows a note.

## Coming back, and playing elsewhere

`GameSession` stores the match or the lobby the player is in, and goes back to it after a drop or a fresh start of
the app: `rejoin` for a match, `join-room` for a table that hasn't started, for 15 minutes (the server keeps the
seat for less). A player who has just pressed something gets three tries to connect, as on the website, before hearing
that the game isn't answering; the network's own reason goes to logcat only (`no connection:`). When the server says `session-replaced`, another device has taken the seat: everything stops behind
"Playing on another device" until the player presses "Play here". Nothing may take the seat back by itself, or two
devices would take it from each other for ever.

Giving up a match or a table may happen with no connection to say it on, so it is also written down
(`SessionStore.left`). The next connection starts by saying it, on a connection of its own (`sayWeLeft`). Sitting down
anywhere clears the note, so it can't end a later match. While the server still has us in the old seat, the next table
is asked for again every second instead of going back to the match.

A card shows on the table before the server has taken it. When it refuses the card, or had already played another for
us, the session asks for the table with `rejoin` on the same connection (`correctTable`), and the snapshot puts the card
back. `cardReturned` says why.

## Screen readers

A whole match can be played with TalkBack. The table is SDL's, which a screen reader can't see into, so
`TableReader` (`ui/Reader.kt`) lays a node over each card of the hand, where `table_fan_bounds` says it's drawn, and
one over the trick. They draw nothing and take no touches: without a reader, fingers still reach the table. `Narrator`
(`android/core`) says what happens. The others' bids and cards wait and are said together at our turn or at the end
of the trick. In the screens:

- `readAs` gives a drawing its words, `unread` hides what the Narrator or a neighbour already says
- `readFirst` is where the reader starts in a panel, and `readAfter` on a panel's button is where it comes back to
- buttons smaller than 48 dp get a touch area of 48 dp from Compose by themselves, where there is free room around
  them. So buttons side by side are 48 dp themselves or stand far enough apart, and what scrolls keeps its padding inside
  the scroller, which would cut the area off. Bids in a small window can't have it: there is no room beside them.

## Names

Players' names come apart from their emails, in any script (`player-names`, `docs/agents/architecture-backend.md`).
`GameModel.names` holds them for as long as the connection lasts, and `playerProfile` and `memberDisplayName` turn a
member into a name everywhere, so pass them the names. The player's own is in there from the start, because the server
names nobody to a host alone at a new table. The app sends its own with `set-name` ahead of
`connect-user`, and again when it changes, without a new connection. The email keeps its random ID whatever the name:
that is the player. A table is opened under the name the server answers with. `characters` (`Names.kt`) counts length
as the server does. Show a table's name with `TableName` (`ui/Paper.kt`): a long one loses the end of its player's
name, never the number that tells tables apart. `scrubPlayers` takes names out of whatever goes to Sentry, so give it any new source of them.

## The protocol version

The app sends `(client-hello "android" <version>)` when it connects, using `PROTOCOL_VERSION` in
`android/core`. If that's below the server's minimum, the server answers `update-required` and the app
shows a "please update" screen. Installed apps go stale while the server auto-deploys, so raise
`min-client-protocol` in `server.rkt` only when a change would break apps people already have, and only
once an updated app has been out long enough.

## Asking players to update

From 0.2 the start screen offers a newer version when the Play Store has one (`AppUpdates.kt`, Play's
in-app updates, flexible): an elevated card with "Update now" (no "Later" dismiss). "Update now" opens Play's
own sheet, the download runs while they play, and the card then switches to a green "Restart to update"
button. It's never shown in a match. Nothing needs doing on a release:
Play tells the app. Only a copy installed from Play hears of updates, so test it through internal
testing or internal app sharing. In a debug build, `--es cmd update-available` or `update-ready` on the
debug broadcast shows the offer, and its buttons only log. The 0.1 app predates this; to stop old apps
altogether, use the protocol version above.

Play online (`find-match`, `search-status` and the rest) was added without a bump, at version 1: it only adds
messages, so apps without it keep their private tables. The server ships first: one without it answers
`find-match` with `invalid-request`, and the app would wait on its search screen until Cancel.

## In-app reviews

`AppReviews.kt` asks Google Play to show its native in-app review sheet 1.5 seconds after a match finishes,
once the player has either completed at least two matches or won at least one match (`ReviewPolicy.kt` in
`android/core`), with a 15-day client-side cooldown on top of Play's own quota. It never prompts mid-hand or
on a disconnect, and silently does nothing on sideloaded or debug builds. In a debug build,
`--es cmd review` on the debug broadcast exercises the request.

## The icon

`android/icon/make_icons.py` draws every icon from the app's ensō (`drawable-nodpi/enso.png`) and font:
the adaptive launcher icon with its themed (monochrome) layer, the Play Store icon and feature graphic in
`android/icon/store/`, and the website's icons and favicon. Edit the script and rerun it, rather than
editing the images. It needs Pillow.

## Releasing

The upload key and all four GitHub Actions signing secrets were configured on 2026-11-05. The key
backup and credentials are kept outside this repository. Keep that backup: future uploads must use
the same upload key unless it is reset in Play Console. Never put the key in a build sandbox.

The app is `com.respawnfi.twentyeight` (its Kotlin package stays `dev.synth.app`), targets Android 16 (API 36), and builds for arm64 phones by default.
The version name is `versionName` in `android/app/build.gradle.kts`: raise it there for each release. The version
code is given to the workflow by hand, and every upload needs a higher one than the last, whatever the name.

To release through GitHub Actions:

1. Create the app in Play Console. The first upload fixes its ID as `com.respawnfi.twentyeight`.
2. Enable Play App Signing, letting Google create the app signing key. The configured key is the
   separate upload key, used to authenticate bundles sent to Play.
3. Once: give GitHub the Firebase file, or the workflow refuses to build a release:
   `gh secret set GOOGLE_SERVICES_JSON < google-services.json`.
4. Run the Android workflow by hand on `master` with a version code. It publishes a GitHub pre-release,
   tagged `android-v<versionName>-<versionCode>`, with the signed bundle, its checksum and the commits since
   the last release. A run from any other branch only leaves the bundle as an artifact.
5. Upload the bundle to the internal testing track. Play needs the first upload done by hand.

For a cloud build, leave the `SYNTH_KEYSTORE*` variables unset and run `./gradlew :app:bundleRelease`.
Copy `app/build/outputs/bundle/release/app-release.aab` back to the trusted local machine, load the
signing environment there, and sign it with `jarsigner` (not `apksigner`):

```sh
jarsigner -keystore "$SYNTH_KEYSTORE" -storepass:env SYNTH_KEYSTORE_PASSWORD \
  -keypass:env SYNTH_KEY_PASSWORD -sigalg SHA256withRSA -digestalg SHA-256 \
  -signedjar synth-release.aab app-release.aab "$SYNTH_KEY_ALIAS"
```

Validate the signed AAB with Google's `bundletool validate` and check its signature with
`jarsigner -verify` before uploading. The release must not contain Vulkan validation layers.

Invite links open the app because `app/public/.well-known/assetlinks.json`, served at
`https://28.corrodedlabs.com/.well-known/assetlinks.json` (and still at respawnfi.com, the old name, for
links shared before 0.2), lists Play's app-signing certificate (Play Console →
App integrity → App signing). Builds signed another way, such as debug builds, aren't covered, so their
links open in the browser unless the app is allowed under Settings → Apps → 28 → Open by default.

An invite link first asks the server about its table (`GameController.offerJoin`, through `checkTable` in
`GameSession.kt`): the join button waits on "Finding …", then the start screen shows either the button with
"N seats free" or, in its place, why the table can't be joined. A server too old to answer leaves the join
offered after 4 s, as before. Deploy the server's `room-status` first.

The release app talks to `wss://twenty-eight-game.fly.dev/test`, so deploy the server's `client-hello`
before anyone installs a build. An older server answers `invalid-request`, which the app ignores.
