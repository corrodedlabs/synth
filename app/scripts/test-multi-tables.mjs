// Proves multiple tables can exist at once: two hosts each create a table,
// and a guest joins one by its invite link without disturbing the other.
// (The start screen's open-tables list is gone: Play online replaced it.)
// Usage: node scripts/test-multi-tables.mjs [url]
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL = process.argv[2] ?? "http://localhost:5173/";
const SHOTS = "/tmp/game-shots-tables";
mkdirSync(SHOTS, { recursive: true });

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

const newPlayer = async (label, name) => {
  const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
  page.on("console", (msg) => {
    if (msg.type() === "error") errors.push(`[${label}] ${msg.text()}`);
  });
  page.on("pageerror", (error) => errors.push(`[${label}] ${error}`));
  await page.goto(URL);
  await page.waitForSelector("#play-online", { state: "visible", timeout: 15000 });
  await page.fill("#player-name", name);
  return page;
};

const createTable = async (page) => {
  await page.click("#friends-button");
  await page.click('.mode-card[data-target="6"]');
  await page.click("#create-button");
  await page.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15000 });
  return page.evaluate(() => window.__game.roomName());
};

// --- two hosts, two tables ---
const hostA = await newPlayer("hostA", "Asha");
const hostB = await newPlayer("hostB", "Birju");
const tableA = await createTable(hostA);
const tableB = await createTable(hostB);
console.log(`tables: "${tableA}" and "${tableB}"`);

check("the two tables have their own names", tableA !== tableB);

// --- guest joins table B by its invite link; table A is untouched ---
const guest = await newPlayer("guest", "Guest");
const linkB = await hostB.evaluate(() => window.__game.inviteLink());
await guest.goto(linkB);
await guest.waitForSelector("#join-link:not(.hidden)", { timeout: 15000 });
await guest.fill("#player-name", "Guest");
await guest.click("#join-link");
await guest.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15000 });
await guest.screenshot({ path: `${SHOTS}/01-guest-at-table-b.png` });
await hostB.waitForFunction(() => window.__game.state().members.length === 2, undefined, {
  timeout: 10000,
});
check("guest joined table B (host B sees 2)", true);
check(
  "table A unaffected (still 1 member)",
  (await hostA.evaluate(() => window.__game.state().members.length)) === 1
);

if (errors.length) {
  console.log("CONSOLE ERRORS:");
  for (const error of errors) console.log("  " + error);
}
await browser.close();
if (failures.length || errors.length) {
  console.log(`\n${failures.length} check(s) failed`);
  process.exit(1);
}
console.log("\nall multi-table checks passed");
process.exit(0);
