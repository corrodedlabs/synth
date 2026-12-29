// The phone and a browser find each other from the start screen, through a real server: people tapped there sit down
// at the table drawn on it, an invite turned down, a tapped
// notification, an invite left while the phone's app is in the background and shown on the way back, the invite back,
// another guest made the partner, and a match with bots in the empty seats. The phone is driven with real taps over adb. Needs a debug APK installed,
// the Vite dev server, and a game server with a new GAME-DB. It clears the app's data on that device:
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
  check("the people who are here stand on the start screen", await says("Invite Rohan, online"));
  shot("1-home");

  const guest = async (name) => {
    const made = await (await browser.newContext({ viewport: { width: 390, height: 844 } })).newPage();
    await made.addInitScript((saved) => localStorage.setItem("game28-player-name", saved), name);
    await made.goto(URL_);
    await made.waitForFunction(() => document.getElementById("players-count")?.textContent.includes("online"));
    return made;
  };
  const dev = await guest("Dev");
  const person = await find((n) => n.text.includes("Invite Dev, online"));
  input("tap", `${person.x}`, `${person.y}`);
  check("a tap asks them to a seat at the table", await says("Dev, asked…"));
  shot("2-tapped");
  await dev.click("#invite-other");
  check("a no is said", await says("Dev can't play just now."));
  check("and the start screen is as it was", (await find((n) => n.id === "play-online")) !== undefined);
  await dev.context().close();

  await tap("friends-button");
  await tap("create-button");
  check("the friends' table has the people too", await says("Invite Rohan, online"));
  shot("2-friends-table");
  await tap("leave-table");
  check("leaving it leads back", (await find((n) => n.id === "play-online")) !== undefined);

  await page.click("#players-button");
  check("the phone shows in the browser", await shows(".pl-row", me));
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
  check("an invite is left", await shows(".pl-done", "Invited"));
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
  await tap("make-partner");
  check("one tap makes them our partner", (await says("Meera, partner")) && (await says("Rohan, opponent")));
  shot("7-two-guests");
  adb("shell", "wm", "size", "800x360");
  adb("shell", "wm", "density", "160");
  await sleep(2_500);
  shot("8-sideways");
  screenAsBefore();
  await sleep(1_500);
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
