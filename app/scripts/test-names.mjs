// Players' names as they typed them, wherever a player shows: any script, emoji and a name as long as they come.
// Four people play one table; one renames in the middle of the match, one drops out for the vote.
// Usage: [SIZE=390x844] [OUT=dir] node scripts/test-names.mjs [url]   (server with RECONNECT-GRACE=4 MATCH-TARGET=0
// SEARCH-WAIT-ALONE=20)
// Screenshots land in OUT, by default /tmp/game-shots-names.
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL_ = process.argv[2] ?? "http://localhost:5179/?port=8085";
const SHOTS = process.env.OUT ?? "/tmp/game-shots-names";
const [width, height] = (process.env.SIZE ?? "1280x800").split("x").map(Number);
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

const HOST = "മീര ക്ഷേമ";
const LONG = "Wilhelminawexford WW"; // 20 characters, wide ones, 17 of them one word
const HINDI = "अनिल कुमार 👨‍👩‍👧";
const TAGS = `<b id="x">J</b>`;
const NAMES = [HOST, LONG, HINDI, TAGS];

async function open(name, url = URL_) {
  const page = await (await browser.newContext({ viewport: { width, height } })).newPage();
  page.problems = [];
  page.on("pageerror", (error) => page.problems.push(String(error)));
  page.on("websocket", (socket) => {
    page.sockets = (page.sockets ?? 0) + 1;
    socket.on("framesent", ({ payload }) => {
      const [, email] = /^\(connect-user "([^"]+)"/.exec(String(payload)) ?? [];
      if (email) page.email = email;
    });
  });
  await page.goto(url);
  await page.waitForFunction(() => window.__game);
  if (name) {
    await page.click("#player-name");
    await page.keyboard.insertText(name);
  }
  return page;
}
const texts = (page, selector) =>
  page.evaluate((s) => [...document.querySelectorAll(s)].filter((e) => e.offsetParent).map((e) => e.textContent.trim()), selector);
const until = (page, test, arg, timeout = 20_000) =>
  page.waitForFunction(test, arg, { timeout }).then(() => true, () => false);
const shot = async (page, name) => {
  await sleep(700);
  await page.screenshot({ path: `${SHOTS}/${name}-${width}x${height}.png` });
};
// no name past the window's edge, on another name, broken inside a word, or with the tops or tails of its letters cut off
const fits = (page, selector) =>
  page.evaluate((s) => {
    const boxes = [...document.querySelectorAll(s)].filter((e) => e.offsetParent).map((e) => ({ e, r: e.getBoundingClientRect() }));
    const wrong = boxes.filter(({ r }) => r.left < -1 || r.right > innerWidth + 1 || r.width === 0).map(({ e }) => `off the page: ${e.textContent}`);
    for (const { e } of boxes) if (getComputedStyle(e).overflow !== "visible" && e.scrollHeight > e.clientHeight + 1) wrong.push(`cut: ${e.textContent} ${e.scrollHeight}>${e.clientHeight}`);
    for (const { e } of boxes) {
      const text = e.firstChild;
      for (const word of text.data.matchAll(/\S+/gu)) {
        const range = document.createRange();
        range.setStart(text, word.index);
        range.setEnd(text, word.index + word[0].length);
        const lines = [...range.getClientRects()].filter((rect) => rect.width > 0);
        if (lines.some((line) => line.top >= lines[0].bottom - 2)) wrong.push(`broken: ${word[0]}`);
      }
    }
    boxes.forEach(({ e, r }, i) => boxes.slice(i + 1).forEach(({ e: f, r: q }) => {
      if (r.left < q.right - 1 && q.left < r.right - 1 && r.top < q.bottom - 1 && q.top < r.bottom - 1) wrong.push(`${e.textContent} on ${f.textContent}`);
    }));
    return wrong;
  }, selector);

const pages = [await open(HOST)];
const host = pages[0];
check("the ring takes a whole letter", (await texts(host, "#home-avatar, .home-avatar"))[0]?.startsWith("മീ") ?? true);
await shot(host, "start");
const longest = await open(LONG);
check("a long name fits its field", await longest.evaluate(() => {
  const field = document.getElementById("player-name");
  return field.scrollWidth <= field.clientWidth + 1;
}));
await shot(longest, "start-long");
await longest.context().close();
await host.click("#friends-button");
await host.click("#create-button");
await until(host, () => window.__game.state().phase === "lobby");
const room = await host.evaluate(() => window.__game.state().roomName);
check("the table is called after its host", room.startsWith(`${HOST}'s table #`), room);
const alone = await texts(host, "#seat-list .player-display-name");
check("alone at the table the host sees their own name as typed", alone[0] === HOST, alone);
const link = await host.evaluate(() => window.__game.inviteLink());
for (const name of NAMES.slice(1)) {
  const page = await open(name, link);
  if (name === LONG) {
    await until(page, () => document.getElementById("join-note").textContent.includes("free"));
    await shot(page, "invite");
  }
  await page.click("#join-link").catch(() => page.evaluate(([n, r]) => window.__game.joinByLink(n, r), [name, room]));
  check(`${name} sits down by the link`, await until(page, () => window.__game.state().phase === "lobby"));
  pages.push(page);
}
await sleep(1000);
for (const page of pages) {
  const seen = await texts(page, "#seat-list .player-display-name");
  check("the lobby shows every name as typed", NAMES.every((name) => seen.includes(name)), seen);
}
check("lobby names fit", (await fits(host, "#seat-list .player-display-name")).length === 0, await fits(host, "#seat-list .player-display-name"));
check("the host can be told apart to remove them", (await host.getAttribute(".kick-button >> nth=0", "title"))?.startsWith("Remove "));
await shot(host, "lobby");
await shot(pages[1], "lobby-guest");

await host.evaluate(() => window.__game.startGame());
for (const page of pages) await until(page, () => window.__game.state().hand.length > 0);
await sleep(1500);
const seats = ".seat-name-label.visible .player-display-name";
for (const [index, page] of pages.entries()) {
  const seen = await texts(page, seats);
  check(`the table shows the three others to ${NAMES[index]}`, NAMES.every((name, i) => (i === index) !== seen.includes(name)), seen);
  check("...and they fit", (await fits(page, seats)).length === 0, await fits(page, seats));
  await shot(page, `table-${index}`);
}

const RENAMED = "José 🔥";
const before = { email: host.email, sockets: host.sockets };
await host.evaluate((name) => window.__game.rename?.(name), RENAMED);
check("a rename in the match shows at every other seat", (await Promise.all(pages.slice(1).map((page) =>
  until(page, ([s, name]) => [...document.querySelectorAll(s)].some((e) => e.textContent === name), [seats, RENAMED], 5000)))).every(Boolean));
check("...on the same connection, with the same id", host.email === before.email && host.sockets === before.sockets);
await host.reload();
check("a reload comes back to the match under the new name, with the same id",
  (await until(host, () => window.__game?.state().hand.length > 0)) &&
  host.email.split("-").at(-1) === before.email.split("-").at(-1) && (await texts(pages[1], seats)).includes(RENAMED), host.email);

await pages[3].context().close();
const vote = await until(host, () => !document.getElementById("abandon-panel").classList.contains("hidden"), null, 20_000);
check("the vote names who left", vote && (await texts(host, "#abandon-text"))[0].startsWith(TAGS), await texts(host, "#abandon-text"));
check("a name is text, never part of the page", (await host.$("#x")) === null && (await pages[1].$("#x")) === null);
await shot(host, "vote");
for (const page of pages.slice(0, 3)) await page.evaluate(() => window.__game.resolveAbandon("replace"));
await until(host, () => document.getElementById("abandon-panel").classList.contains("hidden"));

const act = (page) =>
  page.evaluate(() => {
    const game = window.__game;
    const request = game.state().pendingRequest;
    if (request?.kind === "bid") (request.minBid ?? 16) <= 16 ? game.bid(16) : game.pass();
    if (request?.kind === "trump") game.trump("hearts");
    if (request?.kind === "play" && game.legalCards()[0]) game.play(game.legalCards()[0]);
  });
const end = Date.now() + 240_000;
while (Date.now() < end && (await host.evaluate(() => window.__game.state().phase)) !== "finished") {
  for (const page of pages.slice(0, 3)) await act(page);
  if ((await host.evaluate(() => window.__game.state().phase)) === "hand-finished") await host.evaluate(() => window.__game.nextHand());
  await sleep(300);
}
check("the match is played out", (await host.evaluate(() => window.__game.state().phase)) === "finished");
await sleep(3500);
await shot(host, "result");
await shot(pages[2], "result-2");

const viewer = await open(LONG);
await viewer.click("#standings-button");
await until(viewer, () => document.querySelectorAll("#leaderboard-list .leaderboard-name").length > 0);
const board = await texts(viewer, "#leaderboard-list .leaderboard-name");
// only the side that won a hand has points to be listed for
check("the standings show the names", [RENAMED, HINDI, LONG].some((name) => board.includes(name)) && !board.includes("player"), board);
await shot(viewer, "standings");

// online: the search screen, and a name the server won't show
const online = await open("Server");
await online.click("#play-online");
await until(online, () => window.__game.state().phase === "searching" && window.__game.state().search.members.length > 0);
const other = await open("ലീല");
await other.click("#play-online");
check("the search shows who was found", await until(online, () =>
  [...document.querySelectorAll("#search-seats .player-display-name")].some((e) => e.textContent === "ലീല"), null, 8000),
  await texts(online, "#search-seats .player-display-name"));
check("a name the game could have shows as Player", (await texts(other, "#search-seats .player-display-name")).includes("Player"));
await shot(other, "search");

// a player without a name of their own is asked for one at the end, and asked again if it can't be shown either
const solo = await open("Guest");
await solo.click("#friends-button");
await solo.click("#create-button");
await until(solo, () => window.__game.state().phase === "lobby");
for (let bots = 0; bots < 3; bots++) {
  await solo.click("#add-bot");
  await until(solo, (n) => window.__game.state().members.length === n, bots + 2);
}
await solo.evaluate(() => window.__game.startGame());
const claiming = () => !document.getElementById("result-claim").classList.contains("hidden");
for (const soloEnd = Date.now() + 240_000; Date.now() < soloEnd && !(await solo.evaluate(claiming)); await sleep(300)) await act(solo);
await solo.fill("#result-claim-input", "Admin");
await solo.click("#result-claim button");
check("a name that can't be shown is asked for again", await until(solo, () =>
  document.getElementById("result-claim-input").placeholder === "Please pick another name" &&
  !document.getElementById("result-claim").classList.contains("hidden"), null, 5000));
await shot(solo, "claim-again");
await solo.fill("#result-claim-input", "  മീര   ക്ഷേമ ");
await solo.click("#result-claim button");
check("a name that can be is saved, and has its place in the standings", await until(solo, () =>
  window.__game.state().phase === "finished" && document.getElementById("result-claim").classList.contains("hidden") &&
  !/Save a name/.test(document.getElementById("result-panel").innerText), null, 5000));
await shot(solo, "claim-saved");

// the name field counts as people do
const typing = await open("👨‍👩‍👧‍👦".repeat(22));
check("the name field holds 20 characters as people see them",
  (await typing.inputValue("#player-name")) === "👨‍👩‍👧‍👦".repeat(20));

const problems = [...pages, viewer, online, other, solo, typing].flatMap((page) => page.problems);
check("no page errors", problems.length === 0, problems);
await browser.close();
if (failures.length) {
  console.error(`\n${failures.length} failed:\n  ${failures.join("\n  ")}`);
  process.exit(1);
}
console.log("\nPASS");
