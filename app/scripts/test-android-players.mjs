// The phone and a browser find each other from the start screen, through a real server: people invited from its
// shelf sit down at the table drawn on it, with nothing over anything else at any size, an invite turned down, a tapped
// notification, an invite left while the phone's app is in the background and shown on the way back, the invite back,
// another guest made the partner, and a match with bots in the empty seats. The phone is driven with real taps over adb. Needs a debug APK installed,
// the Vite dev server, and a game server with a new GAME-DB, started while the app isn't running: an app left over from
// the last run would show there as a second player of the same name. It clears the app's data on that device:
//   node scripts/test-android-players.mjs "http://localhost:5179/?port=8088"
// ADB_SERIAL picks the device and PHONE_SERVER is the server's address from the phone's side.
// Screenshots land in SHOTS, by default /tmp/game-shots-android-players. It exits non-zero on any failure.
import { execFileSync, spawnSync } from "node:child_process";
import { existsSync, mkdirSync, writeFileSync } from "node:fs";
import { chromium } from "playwright";

const URL_ = process.argv[2] ?? "http://localhost:5179/?port=8088";
const SERIAL = process.env.ADB_SERIAL ?? "emulator-5580";
const PHONE_SERVER = process.env.PHONE_SERVER ?? "ws://10.0.2.2:8088/test";
const SHOTS = process.env.SHOTS ?? "/tmp/game-shots-android-players";
const APP = "com.respawnfi.twentyeight";
const ACTIVITY = `${APP}/dev.synth.app.GameActivity`;
mkdirSync(SHOTS, { recursive: true });

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const adb = (...args) => execFileSync("adb", ["-s", SERIAL, ...args], { encoding: "utf8", maxBuffer: 1 << 26 });
// Real input goes to whatever is on screen, so it stops the test rather than touch another app.
const input = (...args) => {
  if (!adb("shell", "dumpsys activity activities | grep topResumedActivity").includes(APP)) {
    console.error("FAIL: another app is on screen, so the test stopped");
    process.exit(3);
  }
  adb("shell", "input", ...args);
};
const shot = (name) =>
  writeFileSync(`${SHOTS}/${name}.png`, spawnSync("adb", ["-s", SERIAL, "exec-out", "screencap", "-p"], { maxBuffer: 1 << 27 }).stdout);
let failed = 0;
const check = (label, ok) => {
  console.log(`${ok ? "ok" : "FAIL"} — ${label}`);
  if (!ok) failed++;
};

const nodes = () =>
  [...adb("exec-out", "uiautomator", "dump", "/dev/tty").matchAll(/<node [^>]*>/g)].map(([node]) => {
    const [, left, top, right, bottom] = node.match(/bounds="\[(\d+),(\d+)\]\[(\d+),(\d+)\]"/)?.map(Number) ?? [];
    return {
      id: node.match(/resource-id="([^"]*)"/)?.[1] ?? "",
      text: `${node.match(/ text="([^"]*)"/)?.[1] ?? ""} ${node.match(/content-desc="([^"]*)"/)?.[1] ?? ""}`.replaceAll("&apos;", "'"),
      box: [left, top, right, bottom],
      x: (left + right) >> 1,
      y: (top + bottom) >> 1,
    };
  });
const find = async (test, timeout = 12_000) => {
  for (const end = Date.now() + timeout; ; ) {
    const all = nodes();
    // Android 16's note over debuggable apps that carry a 4 KB library
    const notice = all.find((n) => n.text.trim() === "Got it") ??
      (all.some((n) => n.text.includes("Don't show again")) ? all.find((n) => n.text.trim() === "OK") : undefined);
    if (notice) adb("shell", "input", "tap", `${notice.x}`, `${notice.y}`);
    const found = notice ? undefined : all.find(test);
    if (found || Date.now() > end) return found;
    await sleep(300);
  }
};
const says = async (text, timeout) => (await find((n) => n.text.includes(text), timeout)) !== undefined;
const tap = async (id) => {
  const node = await find((n) => n.id === id);
  if (!node) {
    shot(`missing-${id}`);
    throw new Error(`the phone never showed ${id}`);
  }
  input("tap", `${node.x}`, `${node.y}`);
};
// What lies over something else on the start screen: seats, the cards between them, buttons and the shelf.
const BUTTONS = ["play-online", "friends-button", "players-start", "players-share", "players-leave", "invite-list", "standings-button", "help-button", "invite-shelf", "person-shelf"];
const overlaps = () => {
  const all = nodes();
  const table = all.find((n) => n.id === "home-table")?.box;
  if (!table) return ["no table"];
  const scale = (table[2] - table[0]) / 320;
  // Our own seat and the cards aren't in the dump: where ui/HomePlayers.kt puts them on its 320 by 200.
  const at = (l, t, r, b) => [table[0] + l * scale, table[1] + t * scale, table[0] + r * scale, table[1] + b * scale];
  const things = [
    ["you", at(137, 149, 183, 195)],
    ["cards", at(96, 62, 224, 144)],
    ...all.filter((n) => /Empty seat|, (partner|opponent|away)$/.test(n.text.trim())).map((n) => [n.text.trim(), n.box]),
    ...all.filter((n) => BUTTONS.includes(n.id)).map((n) => [n.id, n.box]),
  ];
  const found = [];
  things.forEach(([a, p], i) => things.slice(i + 1).forEach(([b, q]) => {
    const wide = Math.min(p[2], q[2]) - Math.max(p[0], q[0]), high = Math.min(p[3], q[3]) - Math.max(p[1], q[1]);
    if (wide > 2 && high > 2) found.push(`${a} / ${b}`);
  }));
  if (things.length < 7) found.push(`only ${things.length} things on screen`);
  return found;
};
const apart = (when) => {
  const found = overlaps();
  check(`nothing overlaps ${when}${found.length ? `: ${found.join("; ")}` : ""}`, found.length === 0);
};
const launch = (...extras) => adb("shell", "am", "start", "-n", ACTIVITY, "--es", "server", PHONE_SERVER, ...extras);

// The screen as it was set, to put back after the look at it sideways.
const [size, density] = ["size", "density"].map((what) => adb("shell", "wm", what).match(/Override \w+: (\S+)/)?.[1] ?? "reset");
const screenAsBefore = () => {
  adb("shell", "wm", "size", size);
  adb("shell", "wm", "density", density);
};

const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});
const page = await browser.newPage({ viewport: { width: 390, height: 844 } });
page.on("pageerror", (error) => check(`no errors in the browser: ${error}`, false));
await page.addInitScript(() => localStorage.setItem("game28-player-name", "Rohan"));
await page.goto(URL_);
const shows = (selector, text, timeout = 15_000) =>
  page.waitForFunction(([s, t]) => [...document.querySelectorAll(s)].some((e) => e.getClientRects().length > 0 && e.textContent.includes(t)),
    [selector, text], { timeout }).then(() => true, () => false);

try {
  adb("shell", "pm", "clear", APP);
  await sleep(3_000); // for a moment after that Android closes the app again
  launch();
  // a busy emulator can lose a letter, and one that has just started all of them
  let me = "";
  for (let tries = 0; me.length < 2 && tries < 4; tries++) {
    await tap("name-input");
    await sleep(1_000);
    input("text", "Asha");
    await sleep(1_500);
    me = (await find((n) => n.id === "name-input")).text.replace("Your name", "").replace("Enter your name", "").trim();
  }
  check(`the phone has a name: ${me}`, me.length > 1);
  input("keyevent", "66");
  check("the start screen says somebody is online", await says("Invite list, players online"));
  check("and doesn't show who until asked", !nodes().some((n) => n.id === "invite-shelf"));
  shot("1-home");
  for (const [name, wide] of [["a tablet on its side", "1280x720"], ["an open foldable", "841x674"], ["a phone on its side", "800x360"]]) {
    adb("shell", "wm", "size", wide);
    adb("shell", "wm", "density", "160");
    await sleep(2_500);
    await tap("name-input");
    await sleep(2_500);
    shot(`1-name-${wide}`);
    check(`the keyboard stays up for the name on ${name}`, adb("shell", "dumpsys input_method").includes("mInputShown=true"));
    input("keyevent", "4");
    await sleep(500);
  }
  screenAsBefore();
  await sleep(2_000);
  await tap("invite-list");
  check("Invite list brings up who is here", await says("Invite Rohan, Online"));
  apart("with the shelf up");
  shot("1-shelf");
  input("keyevent", "4");
  await sleep(500);
  check("Back puts the shelf away, not the app", nodes().some((n) => n.id === "play-online") && !nodes().some((n) => n.id === "invite-shelf"));

  const guest = async (name) => {
    const made = await (await browser.newContext({ viewport: { width: 390, height: 844 } })).newPage();
    await made.addInitScript((saved) => localStorage.setItem("game28-player-name", saved), name);
    await made.goto(URL_);
    await made.waitForFunction(() => document.getElementById("players-count")?.textContent.includes("online"));
    return made;
  };
  const dev = await guest("Dev");
  await tap("invite-list");
  const person = await find((n) => n.text.includes("Invite Dev, Online"));
  input("tap", `${person.x}`, `${person.y}`);
  // A build with google-services.json asks about notifications at the first invite.
  const allow = await find((n) => n.id === "com.android.permissioncontroller:id/permission_allow_button", 5_000);
  if (allow) {
    adb("shell", "input", "tap", `${allow.x}`, `${allow.y}`); // Android's own question, not the app's
    console.log("the phone asked about notifications, and may send them");
  }
  check("a tap marks them as asked", await says("Dev, Online, invite sent"));
  check("and nobody sits at the table yet", nodes().filter((n) => n.text.trim() === "Empty seat").length === 3);
  apart("while they are asked");
  shot("2-tapped");
  await dev.click("#invite-other");
  check("a no is said", await says("Dev can't play just now."));
  check("and the start screen is as it was", (await find((n) => n.id === "play-online")) !== undefined);
  await dev.evaluate(() => { window.__game.playOnline("Dev"); });
  await dev.waitForTimeout(500);
  await dev.evaluate(() => window.__game.playBotsNow());
  check("somebody in a match shows as playing", await says("Dev, Playing", 25_000));
  shot("2-playing");
  await dev.context().close();
  check("and somebody gone shows when they were last here", await says("Dev, Seen just now", 70_000));
  shot("2-gone");
  const tapText = async (text) => {
    const node = await find((n) => n.text.trim() === text);
    if (!node) throw new Error(`the phone never showed "${text}"`);
    input("tap", `${node.x}`, `${node.y}`);
  };
  const block = async () => {
    await tap("block-person");
    check("blocking asks once more", (await find((n) => n.id === "block-sure")) !== undefined);
  };
  await tapText("Dev, Seen just now");
  await sleep(700);
  shot("2-person");
  await block();
  shot("2-block");
  await tap("block-cancel");
  check("and can be thought better of", (await find((n) => n.id === "block-person")) !== undefined);
  await block();
  await tap("block-sure");
  check("somebody blocked leaves the list", (await says("Blocked.")) && !nodes().some((n) => n.text.trim().startsWith("Dev, ")));
  await tap("invite-close");

  await tap("friends-button");
  await tap("create-button");
  await tap("invite-list");
  check("the friends' table has the people too", await says("Invite Rohan, Online"));
  shot("2-friends-table");
  await tap("leave-table");
  check("leaving it leads back", (await find((n) => n.id === "play-online")) !== undefined);

  await page.click("#players-button");
  check("the phone shows in the browser", await shows(".pl-row", me));
  if (await page.evaluate((name) => [...document.querySelectorAll(".pl-row")].filter((row) => row.textContent.includes(name)).length, me) !== 1)
    throw new Error(`two players are called ${me}: stop the app, then start the server with a new GAME-DB`);
  await page.click(`.pl-invite[aria-label="Invite ${me}"]`);
  check("the invite comes on a card", await says("Rohan invites you"));
  shot("3-invited");
  await tap("invite-other");
  check("a no reaches the browser", await shows("#players-status", `${me} can't play just now.`));

  const table = await page.evaluate(() => window.__game.state().roomName);
  launch("--es", "kind", "invite", "--es", "table", `"${table.replaceAll('"', "")}"`);
  check("a tapped notification offers its table", (await find((n) => n.id === "invite-join")) !== undefined);
  shot("4-notified");
  await tap("invite-dismiss");

  adb("shell", "input", "keyevent", "3"); // home
  check("in the background the phone is away", await shows(".pl-row.away", me));
  await page.click(`.pl-invite[aria-label="Invite ${me}"]`);
  const leftOne = await shows(".pl-done", "Sent");
  check(`an invite is left${leftOne ? "" : `: ${await page.evaluate(() => `${document.getElementById("players-status")?.textContent} | ${[...document.querySelectorAll(".pl-row")].map((e) => `${e.className} ${e.textContent}`).join(" | ")}`)}`}`, leftOne);
  await page.click("#players-back");
  await shows("#players-button", "online", 2_000);
  launch();
  check("and shows on the way back", await says("Rohan wanted to play"));
  shot("5-left");
  await tap("invite-main");
  check("inviting back reaches the browser", await shows("#invite-title", `${me} invites you`));
  shot("6-asked");
  await page.click("#invite-main");
  check("who accepts sits down as the partner", await says("Rohan, partner"));
  shot("7-seated");
  const other = await guest("Meera");
  await other.evaluate((name) => window.__game.joinTable(name), await page.evaluate(() => window.__game.state().roomName));
  check("the second guest plays against us", await says("Meera, opponent"));
  const choose = async (name) => {
    const seat = await find((n) => n.text.trim().startsWith(`${name}, `));
    input("tap", `${seat.x}`, `${seat.y}`);
    return (await find((n) => n.id === "person-shelf")) !== undefined;
  };
  check("a tap on a guest brings up what can be done", await choose("Meera"));
  await sleep(600);
  apart("with a guest's shelf up");
  shot("7-person");
  await tap("make-partner");
  check("one tap makes them our partner", (await says("Meera, partner")) && (await says("Rohan, opponent")));
  shot("7-two-guests");
  // Two seated, one of them just moved, and the shelf up or away.
  for (const [name, wide] of [["as it is", null], ["on a small phone", "360x640"], ["on a tiny one", "320x480"], ["sideways", "800x360"]]) {
    if (wide) {
      adb("shell", "wm", "size", wide);
      adb("shell", "wm", "density", "160");
      await sleep(2_000);
    }
    apart(`with two guests ${name}`);
    shot(`8-${wide ?? "phone"}`);
    if (!nodes().some((n) => n.id === "invite-list")) input("swipe", "160", "400", "160", "100", "300");
    await tap("invite-list");
    await sleep(700);
    apart(`with two guests and the shelf ${name}`);
    shot(`8-${wide ?? "phone"}-shelf`);
    await tap("invite-close");
    if (wide) {
      await choose("Rohan");
      await sleep(600);
      apart(`with a guest's shelf ${name}`);
      shot(`8-${wide}-person`);
      await tap("person-close");
    }
  }
  screenAsBefore();
  await sleep(1_500);
  await choose("Meera");
  check("a partner can't be made one again", !nodes().some((n) => n.id === "make-partner"));
  shot("8-person-partner");
  await tap("remove-person");
  check("Remove sends them off the table, and only them",
    await other.waitForFunction(() => window.__game.state().roomName === null, null, { timeout: 10_000 }).then(() => true, () => false) &&
    (await says("Rohan, ")) && !nodes().some((n) => n.text.trim() === "Meera, partner"));
  shot("8-removed");
  await other.evaluate((name) => window.__game.joinTable(name), await page.evaluate(() => window.__game.state().roomName));
  await choose("Meera");
  await block();
  await tap("block-sure");
  check("blocking a guest sends them off the table too",
    await other.waitForFunction(() => window.__game.state().roomName === null, null, { timeout: 10_000 }).then(() => true, () => false));
  await tap("players-start");
  check("bots fill the rest and the match starts",
    await page.waitForFunction(() => window.__game.state().hand.length > 0, null, { timeout: 25_000 }).then(() => true, () => false));
  await sleep(1_500);
  shot("9-match");
  check("the start screen makes way for it", !nodes().some((n) => n.id === "home-table"));
} catch (error) {
  shot("failed");
  check(error.message, false);
} finally {
  screenAsBefore();
}
await Promise.race([browser.close(), sleep(5_000)]);
console.log(failed === 0 ? "\nandroid players: all passed" : `\nandroid players: ${failed} FAILED`);
process.exit(failed === 0 ? 0 : 1);
