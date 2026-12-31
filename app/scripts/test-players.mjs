// Who is here, and inviting them: the number on the start screen, an invite that is accepted, one that is refused,
// one left for a player who is away and shown when they come back, choosing one's partner, and starting with bots.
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
check("nobody else yet", await shows(asha, "#players-count", "Invite players"));
const rohan = await player("Rohan");
const priya = await player("Priya");
const dev = await player("Dev");
check("the start screen counts the others", await shows(asha, "#players-count", "3 players online"));
await shot(asha, "1-home");
await dev.context().close();
check("and hears that one has gone", await shows(asha, "#players-count", "2 players online"));

await asha.click("#players-button");
check("the players who are here", (await shows(asha, ".pl-row", "Rohan")) && (await shows(asha, ".pl-row", "Priya")));
check("and the one who was", (await shows(asha, ".pl-row", "Dev")) && (await shows(asha, ".pl-row.away", "Here just now")));
check("nothing past the window's edge", (await inside(asha, "#players-panel :is(.pl-seat, .pl-row, #players-foot button)")).length === 0);
await shot(asha, "2-players");

await asha.click('.pl-invite[aria-label="Invite Rohan"]');
check("the invited one is shown at the table", await shows(asha, ".pl-seat", "Asked…"));
const place = (name) => asha.evaluate((n) => [...document.querySelectorAll(".pl-seat")].find((e) => e.textContent.includes(n))?.querySelector(".pl-under").textContent, name);
check("in the partner's seat", await asha.evaluate(() => [...document.querySelectorAll(".pl-seat")].findIndex((e) => e.textContent.includes("Rohan"))) === 1);
check("their card arrives", await shows(rohan, "#invite-title", "Asha invites you"));
check("with what is played", await shows(rohan, "#invite-detail", "Quick match · 1 of 4 seated"));
await shot(asha, "3-asked");
await shot(rohan, "4-invited");
check("all of the card is on the screen", await rohan.evaluate(() => {
  const last = document.getElementById("invite-other").getBoundingClientRect();
  return last.bottom <= innerHeight && document.getElementById("invite-title").getBoundingClientRect().top >= 0;
}));
await rohan.click("#invite-main");
check("who accepts sits down", await until(rohan, () => window.__game.state().phase === "lobby"));
check("and is the host's partner", (await until(asha, () => window.__game.state().members.length === 2)) && (await place("Rohan")) === "Partner");
check("and no longer among the others", await until(asha, () => ![...document.querySelectorAll(".pl-row")].some((e) => e.textContent.includes("Rohan"))));

await asha.click('.pl-invite[aria-label="Invite Priya"]');
check("the next card says two are seated", await shows(priya, "#invite-detail", "2 of 4 seated"));
await priya.click("#invite-other");
check("a no is said kindly", await shows(asha, "#players-status", "Priya can't play just now."));
check("the refused card is gone", await until(priya, () => document.getElementById("invite-card").classList.contains("hidden")));

await asha.click('.pl-invite[aria-label="Invite Dev"]');
check("an invite is left", await shows(asha, ".pl-done", "Invited"));
await shot(asha, "5-left");

// another comes by the table's link, and the host would rather play with them
const meera = await player("Meera");
await shows(meera, "#players-count", "online"); // connected
await meera.evaluate((name) => window.__game.joinTable(name), await asha.evaluate(() => window.__game.state().roomName));
check("and isn't on the list any more", await until(asha, () => ![...document.querySelectorAll(".pl-row")].some((e) => e.textContent.includes("Meera"))));
check("the second to come plays against the host", (await shows(asha, ".pl-seat .pl-name", "Meera")) && (await place("Meera")) === "Opponent");
await shot(asha, "6-two-guests");
check("only the host can remove anyone", (await rohan.locator(".pl-remove, .kick-button").count()) === 0);
await asha.click('.pl-remove[aria-label="Remove Meera"]');
check("Remove sends them off the table", (await until(asha, () => window.__game.state().members.length === 2)) &&
  (await until(meera, () => window.__game.state().roomName === null)) && (await place("Rohan")) === "Partner");
await meera.evaluate((name) => window.__game.joinTable(name), await asha.evaluate(() => window.__game.state().roomName));
await shows(asha, ".pl-seat .pl-name", "Meera");
check("only the host can change that", (await rohan.locator(".partner-button").count()) === 0);
await asha.click('.pl-seat button[aria-label="Make Meera your partner"]');
check("one tap makes them partners",
  (await until(asha, () => document.querySelectorAll(".pl-seat")[1].textContent.includes("Meera"))) && (await place("Rohan")) === "Opponent");
await asha.click("#players-back");
check("the table's own screen offers it too", await shows(asha, "#seat-list li", "Make partner"));
await shot(asha, "7-lobby");
await asha.click("#lobby-players");

await asha.click("#players-start");
check("bots fill the rest and the match starts",
  (await until(asha, () => window.__game.state().hand.length > 0, null, 25_000)) &&
  (await until(rohan, () => window.__game.state().hand.length > 0, null, 25_000)));
check("and they are partners in the match", await asha.evaluate(() => (window.__game.state().seatNames ?? [])[2]?.toLowerCase().startsWith("meera")));
check("the players screen makes way for it", await asha.evaluate(() => document.getElementById("players-panel").classList.contains("hidden")));

await priya.click("#players-button");
check("someone in a match can't be asked", (await shows(priya, ".pl-row", "In a match")) && !(await priya.locator('.pl-invite[aria-label="Invite Rohan"]').count()));
await priya.click("#players-back");
check("the back button can be tapped", await until(priya, () => document.getElementById("players-panel").classList.contains("hidden")));
await priya.click("#players-button");
await priya.keyboard.press("Escape");
check("Escape leads back to the start screen", await until(priya, () => document.getElementById("players-panel").classList.contains("hidden")));

// a phone that stays: the same browser closes the page and opens it later
const kavya = await player("Kavya");
await shows(priya, "#players-count", "4 players online");
await kavya.goto("about:blank");
await priya.click("#players-button");
check("Kavya has left", await shows(priya, ".pl-row.away", "Kavya"), await priya.locator("#players-list").innerText());
await priya.click('.pl-invite[aria-label="Invite Kavya"]');
await shows(priya, ".pl-done", "Invited");
await kavya.goto(URL_);
check("a left invite is shown when they open the game", await shows(kavya, "#invite-title", "Priya wanted to play"));
check("and that its sender is here now", await shows(kavya, "#invite-detail", "online now"));
await shot(kavya, "8-left-for-you");
await kavya.click("#invite-main");
check("inviting back asks at once", await shows(priya, "#invite-title", "Kavya invites you"));
await priya.click("#invite-other");
await shows(kavya, "#players-status", "Priya can't play just now."); // until then the table waits for her
await kavya.keyboard.press("Escape");
await shows(kavya, "#players-button", "online");
await kavya.reload();
check("a left invite is shown once", !(await shows(kavya, "#invite-title", "wanted to play", 4_000)));
check("no errors on any page", problems.length === 0, problems);

await Promise.race([browser.close(), sleep(5_000)]);
console.log(failures.length === 0 ? "\nplayers: all passed" : `\nplayers: ${failures.length} FAILED\n${failures.join("\n")}`);
process.exit(failures.length === 0 ? 0 : 1);
