// The move from respawnfi.com to 28.corrodedlabs.com keeps a player's saved settings: the old name's home
// page hands its game28- keys to the new name, which takes each one only when it has none of its own.
// Both names are served from a local build (npm run build && npx vite preview --port 4173):
//   HEADED=1 node scripts/test-domain-move.mjs [http://localhost:4173]
// The redirects themselves are the edge function's, tested in netlify/lib/domain-move.test.ts.
import { chromium } from "playwright";

const BUILD = process.argv[2] ?? "http://localhost:4173";
const OLD = "https://respawnfi.com";
const NEW = "https://28.corrodedlabs.com";

const browser = await chromium.launch({ headless: !process.env.HEADED, channel: process.env.CI ? undefined : "chrome" });
const context = await browser.newContext();
// Both names answer from the local build. The game server isn't needed: nothing here plays.
await context.route(/^https:\/\/(respawnfi\.com|28\.corrodedlabs\.com)\//, async (route) => {
  const url = new URL(route.request().url());
  const response = await fetch(`${BUILD}${url.pathname}${url.search}`);
  await route.fulfill({
    status: response.status,
    headers: Object.fromEntries(response.headers),
    body: Buffer.from(await response.arrayBuffer()),
  });
});
await context.route(/^wss?:/, (route) => route.abort());

let failures = 0;
const check = (ok, what) => {
  console.log(`${ok ? "ok  " : "FAIL"} ${what}`);
  if (!ok) failures++;
};
const saved = (page) =>
  page.evaluate(() => Object.fromEntries(Object.keys(localStorage).filter((k) => k.startsWith("game28-")).map((k) => [k, localStorage.getItem(k)])));

const page = await context.newPage();

// A player who has only ever played on the old name.
await page.goto(`${NEW}/rules/`); // a page that doesn't take anything over, to start the new name empty
await page.goto(`${OLD}/rules/`);
await page.evaluate(() => {
  localStorage.setItem("game28-player-name", "Asha");
  localStorage.setItem("game28-player-id", "asha-123456@game.local");
  localStorage.setItem("game28-match-length", "6");
  localStorage.setItem("unrelated", "stays behind");
});

await page.goto(`${OLD}/?join=Diwali%20night`);
await page.waitForURL(`${NEW}/?join=Diwali%20night`, { timeout: 15_000 });
check(page.url() === `${NEW}/?join=Diwali%20night`, `the invite lands on the new name, without the hand-over in its address (${page.url()})`);
const moved = await saved(page);
check(moved["game28-player-name"] === "Asha", "the name came across");
check(moved["game28-player-id"] === "asha-123456@game.local", "the seat's id came across");
check(moved["game28-match-length"] === "6", "the match length came across");
check(!("unrelated" in (await page.evaluate(() => ({ ...localStorage })))), "nothing but the game's keys came across");
check((await page.inputValue("#player-name").catch(() => "")) === "Asha", "the start screen shows the name");

// A player who has since been to the new name keeps what they have there.
await page.goto(`${OLD}/rules/`);
await page.evaluate(() => localStorage.setItem("game28-player-name", "Old name"));
await page.goto(`${OLD}/`);
await page.waitForURL(`${NEW}/`, { timeout: 15_000 });
check((await saved(page))["game28-player-name"] === "Asha", "an existing name on the new name isn't overwritten");

await browser.close();
if (failures) {
  console.log(`\n${failures} domain-move check(s) failed`);
  process.exit(1);
}
console.log("\nall domain-move checks passed");
