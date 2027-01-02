// Takes the five app screenshots for the Play listing from the Android app itself: a game with four players, all made
// up, through a real server. bake-store.mjs frames them. Needs a debug APK installed, the Vite dev server, and a game
// server with a new GAME-DB for each run. It clears the app's data on that device:
//   node scripts/shoot-store.mjs <out folder> "http://localhost:5179/?port=8088"
// TABLET=1 takes them for tablets, on their side. ADB_SERIAL picks the device and PHONE_SERVER is the server's address
// from the phone's side.
import { execFileSync, spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { chromium } from "playwright";

const [OUT, URL_ = "http://localhost:5179/?port=8088"] = process.argv.slice(2);
if (!OUT) {
  console.error("usage: node scripts/shoot-store.mjs <out folder> [url]");
  process.exit(2);
}
const SERIAL = process.env.ADB_SERIAL ?? "emulator-5580";
const PHONE_SERVER = process.env.PHONE_SERVER ?? "ws://10.0.2.2:8088/test";
const APP = "com.respawnfi.twentyeight";
mkdirSync(OUT, { recursive: true });

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const adb = (...args) => execFileSync("adb", ["-s", SERIAL, ...args], { encoding: "utf8", maxBuffer: 1 << 26 });
const tapAt = ({ x, y }) => adb("shell", "input", "tap", `${x}`, `${y}`);
const shot = (name) => {
  writeFileSync(`${OUT}/${name}.png`, spawnSync("adb", ["-s", SERIAL, "exec-out", "screencap", "-p"], { maxBuffer: 1 << 27 }).stdout);
  console.log(`took ${name}`);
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
const find = async (test, what, timeout = 20_000) => {
  for (const end = Date.now() + timeout; ; ) {
    const all = nodes();
    // Android's own notes, over a full-screen app and over debuggable ones
    const notice = all.find((n) => n.text.trim() === "Got it") ??
      (all.some((n) => n.text.includes("Don't show again")) ? all.find((n) => n.text.trim() === "OK") : undefined);
    if (notice) tapAt(notice);
    const found = notice ? undefined : all.find(test);
    if (found) return found;
    if (Date.now() > end) {
      shot("failed");
      throw new Error(`the app never showed ${what}`);
    }
    await sleep(300);
  }
};
const tap = async (id) => tapAt(await find((n) => n.id === id, id));

// What the app says to the debug bridge, as test-android-match.mjs reads it.
const ask = async (cmd) => {
  adb("logcat", "-c");
  adb("shell", "am", "broadcast", "-n", `${APP}/dev.synth.app.DebugBridge`, "--es", "cmd", cmd);
  await sleep(300);
  return adb("logcat", "-d");
};
const appState = async () => {
  const line = (await ask("state")).split("\n").find((l) => l.includes("phase=")) ?? "";
  return Object.fromEntries([...line.matchAll(/(\w+)=([^ ]*)/g)].map(([, key, value]) => [key, value]));
};
const cards = async () =>
  [...(await ask("dump")).matchAll(/table: card (\S+) (\d+) (-?\d+) (-?\d+) legal=(\d) armed=(\d)/g)]
    .map(([, name, , x, y, legal, armed]) => ({ name, x: +x, y: +y, legal: legal === "1", armed: armed === "1" }));

const browser = await chromium.launch({ channel: process.env.CI ? undefined : "chrome", headless: !process.env.HEADED, args: ["--mute-audio"] });
const friend = async (name) => {
  const page = await (await browser.newContext({ viewport: { width: 390, height: 700 } })).newPage();
  await page.addInitScript((saved) => localStorage.setItem("game28-player-name", saved), name);
  await page.goto(URL_);
  await page.waitForFunction(() => window.__game?.state().phase === "idle");
  await sleep(2_500); // until the server has the name
  return page;
};
// A friend takes their turn: bids once while it's cheap, so that there are bids to see, then leaves it to the phone.
const plays = (page) =>
  page.evaluate(() => {
    const model = window.__game.state();
    const asked = model.pendingRequest;
    if (asked?.kind === "bid") {
      if (asked.minBid <= 18 && !window.hasBid) {
        window.hasBid = true;
        window.__game.bid(asked.minBid);
      } else window.__game.pass();
    } else if (asked?.kind === "trump") window.__game.trump("hearts");
    else if (asked?.kind === "play") {
      const legal = window.__game.legalCards();
      if (legal.length) window.__game.play(legal[0]);
    }
    return Boolean(asked);
  });

try {
  // no larger than the frames show them: an emulator draws in software
  const [size, density] = process.env.TABLET ? ["1600x900", "200"] : ["810x1440", "315"];
  adb("shell", "settings", "put", "secure", "immersive_mode_confirmations", "confirmed");
  // The name is typed upright: a tablet on its side closes the keyboard again at once, in 0.9 and before.
  adb("shell", "wm", "size", size.split("x").sort((a, b) => a - b).join("x"));
  adb("shell", "wm", "density", density);
  adb("shell", "pm", "clear", APP);
  adb("shell", "pm", "grant", APP, "android.permission.POST_NOTIFICATIONS");
  await sleep(3_000); // Android closes the app once more just after clearing it
  for (const name of ["Joseph", "Anu"]) {
    const page = await friend(name);
    await sleep(1_500);
    await page.context().close();
  }
  const friends = {};
  for (const name of ["Meera", "Rohan", "Dev"]) friends[name] = await friend(name);

  adb("shell", "am", "start", "-n", `${APP}/dev.synth.app.GameActivity`, "--es", "server", PHONE_SERVER);
  for (let tries = 0; tries < 4; tries++) {
    await tap("name-input");
    await sleep(1_000);
    adb("shell", "input", "text", "Asha");
    await sleep(1_500);
    if ((await find((n) => n.id === "name-input", "the name")).text.includes("Asha")) break;
  }
  // Escape puts the keyboard away. Enter would do too, but Android then shades the table, as for somebody on real keys.
  adb("shell", "input", "keyevent", "111");
  adb("shell", "wm", "size", size);
  await sleep(4_000);
  if (adb("shell", "dumpsys input_method").includes("mInputShown=true")) adb("shell", "input", "keyevent", "4");
  await sleep(1_500);
  await tap("invite-list");
  await find((n) => n.text.includes("Invite Dev, Online"), "Dev in the list");
  await sleep(1_500);
  shot("people");

  for (const name of Object.keys(friends)) {
    tapAt(await find((n) => n.text.includes(`Invite ${name}, Online`), `${name} to invite`));
    await friends[name].click("#invite-main", { timeout: 20_000 });
    await friends[name].waitForFunction(() => window.__game.state().phase === "lobby", null, { timeout: 15_000 });
    await sleep(1_500);
    if (name !== "Dev" && !nodes().some((n) => n.id === "invite-shelf")) await tap("invite-list");
  }
  if (nodes().some((n) => n.id === "invite-shelf")) adb("shell", "input", "keyevent", "4");
  await sleep(2_000);
  shot("friends");
  await tap("players-start");

  const taken = new Set();
  for (const end = Date.now() + 8 * 60_000; !taken.has("play"); ) {
    if (Date.now() > end) throw new Error("the game took too long");
    const state = await appState();
    // Three cards down, ours among them, and a friend to think: nothing in our hand is greyed out.
    if (taken.has("trump") && state.pending !== "Play" && +state.played === 3 && +state.hand >= 4 && state.match === "0-0") {
      await sleep(1_500);
      shot("play");
      taken.add("play");
      break;
    }
    for (const page of Object.values(friends)) if (await plays(page)) break; // one at a time, to stop there
    if (state.pending === "Bid") {
      await sleep(1_500);
      if (!taken.has("bid")) shot("bid");
      taken.add("bid");
      await tap(`bid-${state.minBid}`);
    } else if (state.pending === "Trump") {
      await sleep(1_500);
      if (!taken.has("trump")) shot("trump");
      taken.add("trump");
      await tap("trump-spades");
    } else if (state.pending === "Play") {
      await sleep(1_200);
      const card = (await cards()).find((c) => c.legal);
      if (!card) continue;
      tapAt(card);
      await sleep(500);
      const raised = (await cards()).find((c) => c.name === card.name);
      if (raised?.armed) tapAt(raised);
    }
    await sleep(500);
  }
} catch (error) {
  console.error(`FAIL: ${error.message}`);
  process.exitCode = 1;
} finally {
  adb("shell", "wm", "size", "reset");
  adb("shell", "wm", "density", "reset");
  await browser.close();
}
