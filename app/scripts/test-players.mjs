// Who is here, and inviting them: the number on the start screen, an invite that is accepted, one that is refused,
// one left for a player who is away and shown when they come back, hiding, blocking, and starting with bots.
// Usage: [HEADED=1] [SIZE=390x844] [OUT=dir] node scripts/test-players.mjs [url]   (a server with a fresh GAME-DB)
// Screenshots land in OUT, by default /tmp/game-shots-players.
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL_ = process.argv[2] ?? "http://localhost:5179/?port=8088";
const SHOTS = process.env.OUT ?? "/tmp/game-shots-players";
const [width, height] = (process.env.SIZE ?? "390x844").split("x").map(Number);
mkdirSync(SHOTS, { recursive: true });
const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});
const failures = [];
const check = (label, ok, got = "") => {
  console.log(`${ok ? "ok" : "FAIL"} — ${label}${got === "" ? "" : ` (${typeof got === "string" ? got : JSON.stringify(got)})`}`);
  if (!ok) failures.push(label);
};
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const problems = [];

// A player who has been here before, so their start screen connects by itself. Each has a context of its own, as on
// a phone of their own.
async function player(name) {
  const context = await browser.newContext({ viewport: { width, height } });
  await context.addInitScript((saved) => {
    if (location.protocol.startsWith("http")) localStorage.setItem("game28-player-name", saved);
  }, name);
  const page = await context.newPage();
  page.on("pageerror", (error) => problems.push(`${name}: ${error}`));
  await page.goto(URL_);
  await page.waitForFunction(() => window.__game);
  return page;
}
const until = (page, test, arg, timeout = 15_000) =>
  page.waitForFunction(test, arg, { timeout }).then(() => true, () => false);
const shows = (page, selector, text, timeout) =>
  until(page, ([s, t]) => [...document.querySelectorAll(s)].some((e) => e.getClientRects().length > 0 && e.textContent.includes(t)), [selector, text], timeout);
const shot = async (page, name) => {
  await sleep(500);
  await page.screenshot({ path: `${SHOTS}/${name}-${width}x${height}.png` });
};
const inside = (page, selector) =>
  page.evaluate((s) => [...document.querySelectorAll(s)].filter((e) => e.getClientRects().length > 0)
    .filter((e) => { const r = e.getBoundingClientRect(); return r.left < -1 || r.right > innerWidth + 1; }).map((e) => e.textContent.trim()), selector);

const asha = await player("Asha");
check("nobody else yet", await shows(asha, "#players-count", "See who plays"));
check("told once that others can see them", await shows(asha, "#players-note", "Other players can see your name"));
const rohan = await player("Rohan");
const priya = await player("Priya");
const dev = await player("Dev");
check("the start screen counts the others", await shows(asha, "#players-count", "3 players online"));
await shot(asha, "1-home");
await dev.context().close();
check("and hears that one has gone", await shows(asha, "#players-count", "2 players online"));

await asha.click("#players-button");
check("the players who are here", (await shows(asha, ".pl-card", "Rohan")) && (await shows(asha, ".pl-card", "Priya")));
check("and the one who was", (await shows(asha, ".pl-row", "Dev")) && (await shows(asha, ".pl-row", "just now")));
check("nothing past the window's edge", (await inside(asha, "#players-panel :is(.pl-seat, .pl-row, h3, #players-foot button)")).length === 0);
await shot(asha, "2-players");

await asha.click('.pl-card[aria-label="Invite Rohan"]');
check("the invited one is shown at the table", await shows(asha, ".pl-seat", "asked…"));
const askedAt = await asha.evaluate(() => [...document.querySelector(".pl-asked").closest("li").classList].find((c) => /pl-seat-/.test(c)));
check("their card arrives", await shows(rohan, "#invite-title", "Asha invites you"));
check("with what is played", await shows(rohan, "#invite-detail", "Quick match · 1 of 4 seated"));
await shot(asha, "3-asked");
await shot(rohan, "4-invited");
check("all of the card is on the screen", await rohan.evaluate(() => {
  const last = document.getElementById("invite-block").getBoundingClientRect();
  return last.bottom <= innerHeight && document.getElementById("invite-ring").getBoundingClientRect().top >= 0;
}));
await rohan.click("#invite-main");
check("who accepts sits down", await until(rohan, () => window.__game.state().phase === "lobby"));
check("and shows as seated, where they were asked to", await shows(asha, `.${askedAt} .pl-name`, "Rohan"));
check("and no longer among the others", await until(asha, () => ![...document.querySelectorAll(".pl-card")].some((e) => e.textContent.includes("Rohan"))));

await asha.click('.pl-card[aria-label="Invite Priya"]');
check("the next card says two are seated", await shows(priya, "#invite-detail", "2 of 4 seated"));
await priya.click("#invite-other");
check("a no is said kindly", await shows(asha, "#players-status", "Priya can't play just now."));
check("the refused card is gone", await until(priya, () => document.getElementById("invite-card").classList.contains("hidden")));

await asha.click('.pl-row button[aria-label="Leave an invite for Dev"]');
check("an invite is left", await shows(asha, ".pl-left", "Invite left"));
await shot(asha, "5-left");

await asha.click("#players-start");
check("bots fill the rest and the match starts",
  (await until(asha, () => window.__game.state().hand.length > 0, null, 25_000)) &&
  (await until(rohan, () => window.__game.state().hand.length > 0, null, 25_000)));
check("the players screen makes way for it", await asha.evaluate(() => document.getElementById("players-panel").classList.contains("hidden")));

await priya.click("#players-button");
check("someone in a match can't be asked", await shows(priya, ".pl-card:disabled", "In a match"));
await priya.click("#players-listed");
check("a player can hide", await shows(priya, "#players-listed", "can see me: off"));
await priya.click("#players-listed");
await shows(priya, "#players-listed", "can see me: on");
await priya.click("#players-back");
check("the back button can be tapped", await until(priya, () => document.getElementById("players-panel").classList.contains("hidden")));
await priya.click("#players-button");
await priya.keyboard.press("Escape");
check("Escape leads back to the start screen", await until(priya, () => document.getElementById("players-panel").classList.contains("hidden")));

// a phone that stays: the same browser closes the page and opens it later
const kavya = await player("Kavya");
await shows(priya, "#players-count", "3 players online");
await kavya.goto("about:blank");
await priya.click("#players-button");
check("Kavya has left", await shows(priya, ".pl-row", "Kavya"));
await priya.click('.pl-row button[aria-label="Leave an invite for Kavya"]');
await shows(priya, ".pl-row", "Invite left");
await kavya.goto(URL_);
check("a left invite is shown when they open the game", await shows(kavya, "#invite-title", "Priya wanted to play"));
check("and that its sender is here now", await shows(kavya, "#invite-detail", "online now"));
await shot(kavya, "6-left-for-you");
await kavya.click("#invite-main");
check("inviting back asks at once", await shows(priya, "#invite-title", "Kavya invites you"));
await priya.click("#invite-block");
await shows(kavya, "#players-status", "Priya can't play just now."); // until then the table waits for her
await kavya.keyboard.press("Escape");
await shows(kavya, "#players-button", "online");
await kavya.reload();
check("a left invite is shown once", !(await shows(kavya, "#invite-title", "wanted to play", 4_000)));
await kavya.click("#players-button");
await shows(kavya, ".pl-card", "Rohan");
check("who blocked them is out of sight", !(await shows(kavya, ":is(.pl-card, .pl-row)", "Priya", 1_000)));
check("no errors on any page", problems.length === 0, problems);

await Promise.race([browser.close(), sleep(5_000)]);
console.log(failures.length === 0 ? "\nplayers: all passed" : `\nplayers: ${failures.length} FAILED\n${failures.join("\n")}`);
process.exit(failures.length === 0 ? 0 : 1);
