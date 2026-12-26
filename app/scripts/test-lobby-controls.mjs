// Exercises every lobby membership control through the real UI:
// kick a bot, kick a human, guest leaves, host closes the table, and
// disconnect cleanup (a closed tab frees its room). Friends come in by the
// table's invite link: the start screen no longer lists open tables.
// Usage: node scripts/test-lobby-controls.mjs [url]
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL = process.argv[2] ?? "http://localhost:5173/";
const SHOTS = "/tmp/game-shots-lobby";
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

// Play with friends → the match length → Open a table.
const openTable = async (page, target) => {
  await page.click("#friends-button");
  await page.click(`.mode-card[data-target="${target}"]`);
  await page.click("#create-button");
  await page.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15000 });
};

// A friend follows the host's invite link and takes the one-tap join.
const joinByInvite = async (page, link, name) => {
  await page.goto(link);
  await page.waitForSelector("#join-link:not(.hidden):not([disabled])", { timeout: 15000 });
  await page.fill("#player-name", name);
  await page.click("#join-link");
};

// The note an invite link's start screen shows in place of its join button, once the server has said why.
const unavailableNote = async (page) => {
  await page
    .waitForSelector("#join-note.unavailable:not(.hidden)", { timeout: 15000 })
    .catch(() => {});
  return page.evaluate(() => {
    const note = document.getElementById("join-note");
    const button = document.getElementById("join-link");
    return note.classList.contains("unavailable") && !note.classList.contains("hidden") && button.classList.contains("hidden")
      ? note.textContent
      : "";
  });
};

// The start screen's red buttons. There is one: what this visitor most likely came for.
const redButtons = (page) =>
  page.evaluate(() =>
    ["join-link", "play-online", "friends-button", "create-button"].filter((id) => {
      const button = document.getElementById(id);
      const face = getComputedStyle(button, "::before");
      return button.getClientRects().length > 0 && face.content !== "none" && face.backgroundColor === "rgb(163, 60, 46)";
    }).join(" ")
  );

// Whoever opens a dead table's link is told why before any join is offered, on a working start screen.
const inviteIsDead = async (link, why = "") => {
  const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });
  page.on("pageerror", (error) => errors.push(`[late] ${error}`));
  await page.goto(link);
  const note = await unavailableNote(page);
  if (note) check("with no join offered, Play online is the red button", (await redButtons(page)) === "play-online");
  await page.close();
  return note.includes(why) ? note : "";
};

const members = (page) => page.evaluate(() => window.__game.state().members.length);
const waitMembers = (page, expected) =>
  page.waitForFunction((n) => window.__game.state().members.length === n, expected, {
    timeout: 10000,
  });
const atStartScreen = (page) =>
  page.evaluate(() => !document.getElementById("start-screen").classList.contains("hidden"));

// --- setup: pick the QUICK card, then open a table for friends ---
const host = await newPlayer("host", "Host");
check("without an invite Play online is the red button", (await redButtons(host)) === "play-online");
await openTable(host, 2);
const roomName = await host.evaluate(() => window.__game.roomName());
const roomLink = await host.evaluate(() => window.__game.inviteLink());
const subtitle = await host.evaluate(() => document.getElementById("lobby-subtitle").textContent);
check(`host lobby names the table type ("${subtitle}")`, subtitle.includes("to 2"));
await host.click("#add-bot");
await waitMembers(host, 2);
// the explicit-start gate: nothing starts before the table is full
check("start is disabled with 2 of 4 seated",
  await host.evaluate(() => document.getElementById("start-game").disabled));
await host.evaluate(() => window.__game.startGame());
await host.waitForTimeout(500);
check("starting early leaves the table in the lobby",
  (await host.evaluate(() => window.__game.state().phase)) === "lobby");

const guest = await newPlayer("guest", "Gita");
await joinByInvite(guest, roomLink, "Gita");
await guest.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15000 });
await waitMembers(host, 3);
await waitMembers(guest, 3);
check(
  "the joining guest's lobby names the table type too",
  (await guest.evaluate(() => document.getElementById("lobby-subtitle").textContent)).includes(
    "to 2"
  )
);
check("host + bot + guest seated", true);
await host.screenshot({ path: `${SHOTS}/01-host-lobby-kick-buttons.png` });

// guest has a leave button but no kick buttons
check(
  "guest sees Leave, no kick buttons",
  (await guest.evaluate(
    () =>
      document.getElementById("leave-table").textContent === "Leave table" &&
      document.querySelectorAll(".kick-button").length === 0
  ))
);

// --- host kicks the bot ---
await host.locator("#seat-list li", { hasText: "Bot" }).locator(".kick-button").click();
await waitMembers(host, 2);
await waitMembers(guest, 2);
check("bot kicked — both lobbies show 2", true);

// --- host kicks the guest ---
await host.locator("#seat-list li", { hasText: "Gita" }).locator(".kick-button").click();
await waitMembers(host, 1);
await guest.waitForFunction(
  () => !document.getElementById("start-screen").classList.contains("hidden"),
  { timeout: 10000 }
);
check("kicked guest is back at the start screen", await atStartScreen(guest));
const guestStatus = await guest.evaluate(
  () => document.getElementById("status-line").textContent
);
check(`kicked guest sees a message ("${guestStatus}")`, guestStatus.includes("removed"));
await guest.screenshot({ path: `${SHOTS}/02-guest-kicked.png` });

// --- guest rejoins, then leaves voluntarily ---
await joinByInvite(guest, roomLink, "Gita");
await waitMembers(host, 2);
await guest.click("#leave-table");
await waitMembers(host, 1);
await guest.waitForFunction(
  () => !document.getElementById("start-screen").classList.contains("hidden"),
  { timeout: 10000 }
);
check("guest left — host sees 1, guest at start screen", await atStartScreen(guest));

// --- second guest joins; host closes the table ---
await joinByInvite(guest, roomLink, "Gita");
await waitMembers(guest, 2);
await host.click("#leave-table"); // host's button reads "Close table"
await guest.waitForFunction(
  () => !document.getElementById("start-screen").classList.contains("hidden"),
  { timeout: 10000 }
);
const closedStatus = await guest.evaluate(
  () => document.getElementById("status-line").textContent
);
check(`table closed — guest notified ("${closedStatus}")`, closedStatus.includes("closed"));
await host.waitForFunction(
  () => !document.getElementById("start-screen").classList.contains("hidden"),
  { timeout: 10000 }
);
check("host back at start screen", await atStartScreen(host));

// the closed table is gone: its invite link now says so
const closedNote = await inviteIsDead(roomLink, "was closed by its host");
check(`closed table's link says so before offering a join ("${closedNote}")`, closedNote !== "");
const unknownLink = new globalThis.URL(roomLink);
unknownLink.searchParams.set("join", "No such table here");
const unknownNote = await inviteIsDead(unknownLink.toString(), "isn't open any more");
check(`a table the server never had says so too ("${unknownNote}")`, unknownNote !== "");

// --- standings: the leaderboard panel answers from the start screen ---
await host.click("#standings-button");
await host.waitForSelector("#leaderboard-panel:not(.hidden)", { timeout: 15000 });
await host.waitForFunction(
  () => {
    const list = document.getElementById("leaderboard-list");
    return list.children.length >= 1 && !list.textContent.includes("fetching");
  },
  undefined,
  { timeout: 10000 }
);
check("standings panel opens with an answer", true);
await host.click("#leaderboard-close");
// Closed before the answer comes: it must not open again by itself.
await host.evaluate(() => {
  document.getElementById("standings-button").click();
  document.getElementById("leaderboard-close").click();
});
await host.waitForTimeout(1500);
check("closed standings stay closed when an answer comes", !(await host.isVisible("#leaderboard-panel")));

// --- invite links: a shared URL drops a friend straight into the table ---
await openTable(host, 6);
const inviteUrl = await host.evaluate(() => window.__game.inviteLink());
console.log(`invite link: ${inviteUrl}`);
check("lobby offers a share-invite button", await host.evaluate(
  () => !document.getElementById("share-invite").classList.contains("hidden")
));
// clicking it hands the invite URL to the native share sheet — stubbed here
// so the check is deterministic across browsers/headless
const sharedUrl = await host.evaluate(async () => {
  let shared = null;
  navigator.share = (data) => {
    shared = data;
    return Promise.resolve();
  };
  document.getElementById("share-invite").click();
  await new Promise((resolve) => setTimeout(resolve, 100));
  return shared?.url ?? null;
});
check("share sheet receives the invite link", sharedUrl === inviteUrl);
// the WhatsApp button opens a chat with the invite message, link included — window.open stubbed
const whatsApp = await host.evaluate(async () => {
  let opened = null;
  window.open = (url) => {
    opened = url;
    return null;
  };
  document.getElementById("share-whatsapp").click();
  await new Promise((resolve) => setTimeout(resolve, 50));
  return opened;
});
check("WhatsApp invite opens wa.me with the invite link",
  typeof whatsApp === "string" && whatsApp.startsWith("https://wa.me/?text=") &&
  decodeURIComponent(whatsApp.split("text=")[1]).includes(inviteUrl));
const invited = await browser.newPage({ viewport: { width: 1280, height: 800 } });
invited.on("pageerror", (error) => errors.push(`[invited] ${error}`));
await invited.goto(inviteUrl);
await invited.waitForSelector("#join-link:not(.hidden):not([disabled])", { timeout: 15000 });
const joinLabel = await invited.evaluate(() => document.getElementById("join-link").textContent);
const inviteRoom = await host.evaluate(() => window.__game.state().roomName);
check(`invite start screen names the table ("${joinLabel}")`, joinLabel.includes(inviteRoom));
const seatsNote = await invited.evaluate(() => document.getElementById("join-note").textContent);
check(`and says how many seats are free ("${seatsNote}")`, seatsNote === "3 seats free");
check("and Join is the only red button", (await redButtons(invited)) === "join-link");
await invited.fill("#player-name", "Linked");
await invited.click("#friends-button");
check("with friends' tables too", (await redButtons(invited)) === "join-link");
await invited.click("#friends-back");
// Tab goes from the name to joining, and then to the other ways to play.
await invited.focus("#player-name");
const tabbed = [];
for (let i = 0; i < 3; i++) {
  await invited.keyboard.press("Tab");
  tabbed.push(await invited.evaluate(() => document.activeElement.id));
}
check(`Tab reaches Join first (${tabbed.join(", ")})`, tabbed.join() === "join-link,play-online,friends-button");
await invited.click("#join-link");
await invited.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15000 });
await invited.waitForFunction(() => window.__game.state().members.length === 2, undefined, {
  timeout: 10000,
});
check("invited friend lands in the host's lobby", true);
// The seats left and right of them: the host, with a line under the name, and an empty one.
for (const [width, height] of [[320, 568], [390, 844], [844, 390], [1280, 800]]) {
  await invited.setViewportSize({ width, height });
  const [left, right] = await invited.evaluate(() =>
    [3, 1].map((view) => document.querySelector(`#seat-list .seat-view-${view} :is(.player-avatar, .empty-ring)`).getBoundingClientRect().top)
  );
  check(`${width}×${height}: the side seats' rings are level (${left.toFixed(1)}, ${right.toFixed(1)})`, Math.abs(left - right) <= 1);
}
await host.waitForFunction(() => window.__game.state().members.length === 2, undefined, {
  timeout: 10000,
});
await invited.close();

// --- an invite that goes stale while it's open (the table closes first) must hand back a working start
// screen that says why ---
const late = await browser.newPage({ viewport: { width: 1280, height: 800 } });
late.on("pageerror", (error) => errors.push(`[late] ${error}`));
await late.goto(inviteUrl);
await late.waitForSelector("#join-link:not(.hidden):not([disabled])", { timeout: 15000 });
await host.click("#leave-table"); // close this table before the next section
await host.waitForSelector("#start-screen:not(.hidden)", { timeout: 10000 });
await late.fill("#player-name", "Late");
await late.click("#join-link");
await late.waitForSelector("#start-screen:not(.hidden)", { timeout: 15000 });
check(
  "stale invite falls back to the normal start screen",
  await late.evaluate(() => !document.getElementById("start-screen").classList.contains("hidden"))
);
check(
  "the dead table's join button is gone",
  await late.evaluate(() => document.getElementById("join-link").classList.contains("hidden"))
);
const lateNote = await unavailableNote(late);
check(`the failure is explained ("${lateNote}")`, lateNote.includes("was closed by its host"));
check("and Play online is the red button again", (await redButtons(late)) === "play-online");
await late.close();

// --- disconnect: host makes a new table, then the tab dies. The table waits for them for the server's
// LOBBY-HOLD-SECONDS; pass the same number as HOLD to see it cleaned up after that ---
await openTable(host, 6);
const room2Link = await host.evaluate(() => window.__game.inviteLink());
await host.close(); // simulates a closed tab / lost connection
await guest.waitForTimeout(1500);
check("disconnected host's table waits for them", !(await inviteIsDead(room2Link)));
if (process.env.HOLD) {
  await guest.waitForTimeout(Number(process.env.HOLD) * 1000);
  check("and is cleaned up when they don't come back", await inviteIsDead(room2Link));
}

if (errors.length) {
  console.log("CONSOLE ERRORS:");
  for (const error of errors) console.log("  " + error);
}
await browser.close();
if (failures.length) {
  console.log(`\n${failures.length} check(s) failed`);
  process.exit(1);
}
console.log("\nall lobby-control checks passed");
process.exit(errors.length === 0 ? 0 : 1);
