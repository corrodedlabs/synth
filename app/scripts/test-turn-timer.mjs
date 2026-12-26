// A player who doesn't play when it's their turn: "Your turn" counts the last seconds down, the server plays
// a legal card for them when the time is up, the table says so, and the hand plays on. Needs a server with a
// short timer: TURN-SECONDS=15 racket server.rkt --port 8084, then
//   HEADED=1 node scripts/test-turn-timer.mjs "http://localhost:5179/?port=8084"
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL = process.argv[2] ?? "http://localhost:5179/?port=8084";
const SHOTS = "/tmp/game-shots-turn-timer";
mkdirSync(SHOTS, { recursive: true });

const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});
const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
const errors = [];
page.on("pageerror", (error) => errors.push(String(error)));
page.on("console", (msg) => {
  if (msg.type() === "error") errors.push(msg.text());
});
const fail = async (message) => {
  await page.screenshot({ path: `${SHOTS}/failure.png` });
  console.error(`FAIL: ${message}`);
  await browser.close();
  process.exit(1);
};

const state = () =>
  page.evaluate(() => {
    const s = window.__game.state();
    const status = document.getElementById("status-line");
    const moment = document.getElementById("table-moment");
    return {
      phase: s.phase,
      pending: s.pendingRequest,
      hand: s.hand.map((card) => card.id),
      status: status?.textContent ?? "",
      clock: status?.dataset.clock ?? null,
      moment: moment?.classList.contains("visible") ? moment.textContent ?? "" : "",
      legal: window.__game.legalCards(),
    };
  });

await page.goto(URL);
await page.waitForSelector("#play-online", { state: "visible", timeout: 15000 });
await page.fill("#player-name", "Slow");
await page.click("#play-online");
await page.waitForSelector("#search-panel:not(.hidden)", { timeout: 15000 });
if ((await page.evaluate(() => window.__game.state().phase)) === "searching") await page.click("#search-bots-now");
await page.waitForFunction(() => window.__game.state().seatNames !== null, undefined, { timeout: 15000 });

let waited = false; // the one turn we let run out
let clocks = new Set();
let sawMoment = false;
let plays = 0;
const end = Date.now() + 150_000;
while (Date.now() < end) {
  const s = await state();
  if (s.phase === "hand-finished" || s.phase === "finished") break;
  const kind = s.pending?.kind;
  if (kind === "bid") {
    const passable = await page.evaluate(() => !document.getElementById("bid-pass")?.classList.contains("hidden"));
    await page.evaluate(
      ([min, pass]) => (pass ? window.__game.pass() : window.__game.bid(min)),
      [s.pending.minBid, passable]
    );
  } else if (kind === "trump") {
    await page.evaluate(() => window.__game.trump("spades"));
  } else if (kind === "play" && !waited) {
    // Sit on our hands: watch the clock go down, then the server play for us.
    waited = true;
    const before = s.hand.length;
    const turnEnd = Date.now() + 25_000;
    while (Date.now() < turnEnd) {
      const now = await state();
      if (now.clock !== null) clocks.add(now.clock);
      if (now.clock === "3") await page.screenshot({ path: `${SHOTS}/clock.png` });
      if (now.moment.includes("Time's up")) {
        sawMoment = true;
        await page.screenshot({ path: `${SHOTS}/times-up.png` });
      }
      if (sawMoment && now.hand.length === before - 1 && now.pending === null) break;
      await page.waitForTimeout(150);
    }
    const after = await state();
    console.log(`clock showed ${[...clocks].join(", ")}; hand ${before} → ${after.hand.length}`);
    if (clocks.size < 3) await fail(`the countdown didn't tick: ${[...clocks]}`);
    if (!sawMoment) await fail(`no "Time's up" on the table`);
    if (after.hand.length !== before - 1) await fail(`the server's card didn't leave our hand: ${before} → ${after.hand.length}`);
    if (after.pending !== null) await fail(`still asked to play after the server played for us`);
    if (after.clock !== null) await fail(`the clock stayed up after the turn: ${after.clock}`);
  } else if (kind === "play") {
    // Every later turn, play at once: the game must go on normally.
    const card = s.legal[0];
    if (await page.evaluate((id) => window.__game.play(id), card)) plays++;
  }
  await page.waitForTimeout(250);
}

const last = await state();
console.log(`phase ${last.phase}; ${plays} cards played by hand after the timeout`);
if (!waited) await fail("never got a turn to let run out");
if (last.phase !== "hand-finished" && last.phase !== "finished") await fail(`the hand never finished: ${last.phase}`);
if (plays < 6) await fail(`only ${plays} later cards went through`);
if (errors.length) await fail(`page errors: ${errors.join(" | ")}`);
console.log("PASS: the clock counts down, the server plays for us, and the hand plays on");
await browser.close();
