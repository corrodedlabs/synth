// Play online, end to end against a real server:
//   1. two pages search at the same time: they see each other on the search
//      screen and end up partners (seats 0 and 2) with two bots;
//   2. a lone page cancels a search, searches again and presses
//      "Play with bots now": three bots, at once.
// Usage: node scripts/test-play-online.mjs [url]
// A longer lone wait gives the second page time to arrive on a slow machine:
//   SEARCH-WAIT-ALONE=20 racket server.rkt --port 8082
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL = process.argv[2] ?? "http://localhost:5173/";
const SHOTS = "/tmp/game-shots-online";
mkdirSync(SHOTS, { recursive: true });

// HEADED=1 opens visible browser windows.
const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium")
    ? { executablePath: "/usr/bin/chromium" }
    : { channel: "chrome" }),
  headless: !process.env.HEADED,
  // software GL for Linux CI; Chrome on macOS refuses it and has a real GPU
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});

const errors = [];
const failures = [];
const check = (label, ok) => {
  console.log(`${ok ? "ok" : "FAIL"} — ${label}`);
  if (!ok) failures.push(label);
};

const newPlayer = async (label, name, viewport = { width: 1280, height: 800 }) => {
  const page = await browser.newPage({ viewport });
  page.on("console", (msg) => {
    if (msg.type() === "error") errors.push(`[${label}] ${msg.text()}`);
  });
  page.on("pageerror", (error) => errors.push(`[${label}] ${error}`));
  await page.goto(URL);
  await page.waitForSelector("#play-online", { state: "visible", timeout: 15000 });
  await page.fill("#player-name", name);
  return page;
};

const isBot = (member) => /^bot-\d+$/.test(member);
const shown = (page, id) =>
  page.evaluate((el) => !document.getElementById(el).classList.contains("hidden"), id);
const seatNames = (page) =>
  page.$$eval("#search-seats li", (items) =>
    items.map((item) => (item.classList.contains("empty-seat") ? null : item.dataset.name))
  );
const searchClock = (page) =>
  page.waitForFunction(() => document.getElementById("search-seconds").textContent !== "", undefined, {
    timeout: 15000,
  });
const dealt = (page, timeout) =>
  page.waitForFunction(() => window.__game.state().seatNames !== null, undefined, { timeout });

// --- 1. two people searching at once sit together as partners ---
const asha = await newPlayer("asha", "Asha");
const birju = await newPlayer("birju", "Birju");

await asha.click("#play-online");
await asha.waitForSelector("#search-panel:not(.hidden)", { timeout: 15000 });
await searchClock(asha);
check("the search screen comes up with a clock", true);
check("the start screen is gone", !(await shown(asha, "start-screen")));
const alone = await seatNames(asha);
check(`alone: us and three empty seats (${JSON.stringify(alone)})`,
  alone.filter((name) => name !== null).length === 1);
await asha.screenshot({ path: `${SHOTS}/01-searching-alone.png` });

await birju.click("#play-online");
for (const page of [asha, birju]) {
  await page.waitForFunction(
    () => document.getElementById("search-found").textContent.includes("2 of 4"),
    undefined,
    { timeout: 15000 }
  );
}
const ashaSees = await seatNames(asha);
const birjuSees = await seatNames(birju);
console.log(`asha sees ${JSON.stringify(ashaSees)}, birju sees ${JSON.stringify(birjuSees)}`);
check("each sees the other across the table",
  /birju/i.test(ashaSees[1] ?? "") && /asha/i.test(birjuSees[1] ?? ""));
const before = Number(await asha.evaluate(() => document.getElementById("search-seconds").textContent));
await asha.waitForTimeout(2200);
const after = Number(await asha.evaluate(() => document.getElementById("search-seconds").textContent || "0"));
check(`the seconds count down between messages (${before} → ${after})`, after < before);
await asha.screenshot({ path: `${SHOTS}/02-two-found-asha.png` });
await birju.screenshot({ path: `${SHOTS}/02-two-found-birju.png` });

// the wait runs out (at most the server's cap): bots fill the other two seats
await Promise.all([dealt(asha, 45000), dealt(birju, 45000)]);
const seats = await asha.evaluate(() => window.__game.state().members);
const ashaEmail = await asha.evaluate(() => window.__game.state().seatMembers[0]);
// only Birju's own page has Birju's real email: Asha's has a stand-in, with the same name in front
const birjuOwnEmail = await birju.evaluate(() => window.__game.state().seatMembers[0]);
const birjuEmail = seats.find((member) => member.startsWith("birju-")) ?? "";
check("asha's page isn't told birju's real email", birjuEmail !== "" && !seats.includes(birjuOwnEmail));
console.log(`seats: ${JSON.stringify(seats)}`);
const humanSeats = [seats.indexOf(ashaEmail), seats.indexOf(birjuEmail)].sort();
check(`the two humans are partners in seats 0 and 2 (${humanSeats})`,
  humanSeats[0] === 0 && humanSeats[1] === 2);
check("seats 1 and 3 are bots", isBot(seats[1] ?? "") && isBot(seats[3] ?? ""));
check("asha's partner (top seat) is birju",
  (await asha.evaluate(() => window.__game.state().seatMembers[2])) === birjuEmail);
const birjuPartner = await birju.evaluate(() => window.__game.state().seatMembers[2]);
check("birju's partner (top seat) is asha, by a stand-in too",
  birjuPartner.startsWith("asha-") && birjuPartner !== ashaEmail);
for (const [label, page] of [["asha", asha], ["birju", birju]]) {
  const model = await page.evaluate(() => window.__game.state());
  check(`${label}: an online quick match (online ${model.online}, to ${model.matchTarget})`,
    model.online === true && model.matchTarget === 2);
  check(`${label}: no lobby and no search screen at the table`,
    !(await shown(page, "lobby-panel")) && !(await shown(page, "search-panel")));
}
await asha.screenshot({ path: `${SHOTS}/03-partners-at-the-table.png` });

// a stranger leaving an online match is replaced by a bot at once: no vote
await birju.evaluate(() => window.__game.leaveMatch());
await asha.waitForFunction(
  (email) => !window.__game.state().members.includes(email),
  birjuEmail,
  { timeout: 15000 }
);
const birjuSeat = seats.indexOf(birjuEmail);
check("birju's seat went straight to a bot",
  isBot((await asha.evaluate(() => window.__game.state().members))[birjuSeat] ?? ""));
check("asha was not asked to replace or close", !(await shown(asha, "abandon-panel")));
await asha.evaluate(() => window.__game.leaveMatch());
await asha.waitForSelector("#start-screen:not(.hidden)", { timeout: 10000 });

// --- 2. a lone page: cancel, search again, then Play with bots now ---
const chitra = await newPlayer("chitra", "Chitra", { width: 390, height: 844 });
await chitra.click("#play-online");
await chitra.waitForSelector("#search-panel:not(.hidden)", { timeout: 15000 });
await searchClock(chitra);
await chitra.screenshot({ path: `${SHOTS}/04-phone-searching.png` });
await chitra.click("#search-cancel");
await chitra.waitForSelector("#start-screen:not(.hidden)", { timeout: 10000 });
check("cancel goes back to the start screen", !(await shown(chitra, "search-panel")));
check("and leaves no search behind", (await chitra.evaluate(() => window.__game.state().phase)) === "idle");

await chitra.click("#play-online");
await chitra.waitForSelector("#search-panel:not(.hidden)", { timeout: 15000 });
await searchClock(chitra);
await chitra.click("#search-bots-now");
check("Play with bots now can't be pressed twice",
  await chitra.evaluate(() => document.getElementById("search-bots-now").disabled));
await dealt(chitra, 10000);
const lone = await chitra.evaluate(() => window.__game.state().members);
console.log(`lone seats: ${JSON.stringify(lone)}`);
check("three bots sit with the lone player", lone.filter(isBot).length === 3);
// the dealer shuffles before the cards come, so they land a moment after the seats fill
const handArrived = await chitra
  .waitForFunction(() => window.__game.state().hand.length > 0, undefined, { timeout: 10000 })
  .then(() => true, () => false);
check("the lone player is dealt in", handArrived);
await chitra.screenshot({ path: `${SHOTS}/05-lone-with-bots.png` });
await chitra.evaluate(() => window.__game.leaveMatch());

if (errors.length) {
  console.log("CONSOLE ERRORS:");
  for (const error of errors) console.log("  " + error);
}
await browser.close();
if (failures.length || errors.length) {
  console.log(`\n${failures.length} check(s) failed`);
  process.exit(1);
}
console.log("\nall Play online checks passed");
process.exit(0);
