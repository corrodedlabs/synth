// A match by keyboard alone, and what a screen reader is told of it: the accessibility tree, the announcements and
// where the focus is. The mouse is never used on the player's page; a friend's page and two bots fill the table.
// Usage: [SIZE=390x844] [MOTION=reduce] [OUT=dir] node scripts/test-keyboard.mjs [url]   (server with RECONNECT-GRACE=4)
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL_ = process.argv[2] ?? "http://localhost:5179/?port=8086";
const SHOTS = process.env.OUT ?? "/tmp/game-shots-keyboard";
const [width, height] = (process.env.SIZE ?? "1280x800").split("x").map(Number);
mkdirSync(SHOTS, { recursive: true });
const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});
const failures = [];
const show = (value) => (typeof value === "string" ? value : JSON.stringify(value));
const check = (label, ok, got = "") => {
  console.log(`${ok ? "ok" : "FAIL"} — ${label}${got === "" ? "" : ` (${show(got).slice(0, 400)})`}`);
  if (!ok) failures.push(label);
  return ok;
};
const finish = async () => {
  await browser.close();
  if (failures.length) {
    console.error(`\n${failures.length} failed:\n  ${failures.join("\n  ")}`);
    process.exit(1);
  }
  console.log("\nPASS");
  process.exit(0);
};
// Without this there is no going on: the match can't be played further.
const must = async (label, ok, got) => {
  if (check(label, ok, got)) return;
  await shot("stopped");
  await finish();
};
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

const context = await browser.newContext({
  viewport: { width, height },
  reducedMotion: process.env.MOTION === "reduce" ? "reduce" : "no-preference",
});
const page = await context.newPage();
const problems = [];
page.on("pageerror", (error) => problems.push(String(error)));
// everything put into a live region, as it comes
await page.addInitScript(() => {
  window.__said = [];
  document.addEventListener("DOMContentLoaded", () => {
    for (const id of ["spoken-log", "spoken-now"]) {
      const region = document.getElementById(id);
      if (region) {
        new MutationObserver((records) =>
          records.forEach((record) =>
            record.addedNodes.forEach((node) => window.__said.push({ at: Date.now(), id, text: node.textContent }))
          )
        ).observe(region, { childList: true });
      }
    }
  });
});
const cdp = await context.newCDPSession(page);
// the accessibility tree: every node a screen reader meets, with its role, name and states
const tree = async () => {
  const { nodes } = await cdp.send("Accessibility.getFullAXTree");
  return nodes
    .filter((node) => !node.ignored)
    .map((node) => ({
      role: node.role?.value,
      name: node.name?.value ?? "",
      ...Object.fromEntries((node.properties ?? []).map(({ name, value }) => [name, value.value])),
    }));
};
const state = () => page.evaluate(() => window.__game.state());
const said = () => page.evaluate(() => window.__said);
const heard = async (pattern) => (await said()).some(({ text }) => pattern.test(text));
const until = async (test, timeout = 20_000) => {
  for (const end = Date.now() + timeout; Date.now() < end; await sleep(80)) if (await test()) return true;
  return false;
};
const focus = () =>
  page.evaluate(() => {
    const at = document.activeElement;
    if (!at || at === document.body) return { id: "", name: "", panel: "" };
    return {
      id: at.id,
      card: at.dataset.card ?? null,
      name: at.getAttribute("aria-label") ?? at.textContent.trim(),
      panel: at.closest("#hand-cards, .panel, .popover, #arrange-panel, #start-screen, #search-panel")?.id ?? "",
      marked: at.matches(":focus-visible"),
    };
  });
// A key, when the page has settled: a person needs a moment too.
const press = async (key) => {
  await sleep(700);
  await page.keyboard.press(key);
};
// Tab (or another key) until the focus is where the test says.
const go = async (test, key = "Tab", limit = 40) => {
  for (let tries = 0; tries < limit; tries++) {
    if (test(await focus())) return true;
    await page.keyboard.press(key);
    await sleep(30);
  }
  return test(await focus());
};
const shot = async (name) => {
  await sleep(350);
  await page.screenshot({ path: `${SHOTS}/${name}-${width}x${height}.png` });
};

// --- the start screen
await page.goto(URL_);
await page.waitForFunction(() => window.__game);
check("nothing takes the focus on arrival", (await focus()).id === "");
await go((at) => at.id === "friends-button");
await press("Enter");
check("without a name the focus goes to the name", (await focus()).id === "player-name");
await page.keyboard.type("Kay");
await go((at) => at.id === "standings-button");
await press("Enter");
check("a dialog takes the focus", await until(async () => (await focus()).panel === "leaderboard-panel", 3000), await focus());
let kept = true;
for (let tab = 0; tab < 9; tab++) {
  await page.keyboard.press(tab < 5 ? "Tab" : "Shift+Tab");
  kept &&= (await focus()).panel === "leaderboard-panel";
}
check("...and holds it", kept);
await press("Escape");
check("Escape closes it, back to its button", await until(async () => (await focus()).id === "standings-button", 2000), await focus());
if (await page.evaluate(() => !document.getElementById("leaderboard-panel").classList.contains("hidden"))) {
  await go((at) => at.id === "leaderboard-close");
  await press("Enter");
}
await go((at) => at.id === "friends-button", "Shift+Tab");
await press("Enter");
await go((at) => at.name.startsWith("Quick"), "Shift+Tab");
await press("Enter");
await go((at) => at.id === "create-button");
await press("Enter");

// --- the lobby
await must("a table opens", await until(async () => (await state()).phase === "lobby"));
check("the focus is on the table's name", await until(async () => (await focus()).id === "lobby-title", 2000), await focus());
const friend = await (await browser.newContext()).newPage();
await friend.goto(await page.evaluate(() => window.__game.inviteLink()));
await friend.waitForFunction(() => window.__game);
await friend.fill("#player-name", "Fred");
await friend.click("#join-link");
check("a friend sitting down is said", await until(() => heard(/Fred sat down\. 2 of 4 seats are taken/), 10_000), await said());
for (const seats of [3, 4]) {
  await go((at) => /^Fill the seat/.test(at.name));
  await press("Enter");
  await until(async () => (await state()).members.length === seats);
}
check("with the table full the focus is on Start", await until(async () => (await focus()).id === "start-game", 3000), await focus());
await shot("lobby");
await go((at) => at.id === "start-game");
await press("Enter");

// --- the deal and the bid
await must("the cards are dealt", await until(async () => (await state()).hand.length === 4, 30_000));
check("the first cards are said", await until(() => heard(/Your first cards: .+ of .+, .+ of .+, .+ of .+, .+ of/), 8000));
check("...and who sits where", await heard(/Your partner is .+\. .+ is on your right, .+ on your left/));

const RANKS = { J: "Jack", Q: "Queen", K: "King", A: "Ace" };
const POINTS = { J: ", 3 points", 9: ", 2 points", A: ", 1 point", 10: ", 1 point" };
const nameOf = ({ rank, suit }) => `${RANKS[rank] ?? rank} of ${suit}${POINTS[rank] ?? ""}`;
const handInTree = async () => (await tree()).filter(({ role, name }) => role === "button" && / of (hearts|spades|clubs|diamonds)\b/.test(name));
const seen = { bid: false, trump: false, refused: false, reveal: false, vote: false, next: false };
let arranged = false;
let audited = false;

// the friend plays by itself, until it leaves
const friendPlays = setInterval(() => {
  void friend
    .evaluate(() => {
      const game = window.__game;
      const request = game.state().pendingRequest;
      if (request?.kind === "bid") request.minBid <= 16 ? game.bid(16) : game.pass();
      if (request?.kind === "trump") game.trump("spades");
      if (request?.kind === "play" && game.legalCards()[0]) game.play(game.legalCards()[0]);
    })
    .catch(() => undefined);
}, 700);

const table = () => page.evaluate(() => document.getElementById("table-words")?.innerText ?? "");

async function answer(request, game) {
  if (request.kind === "bid") {
    check("the bid panel has the focus", await until(async () => (await focus()).panel === "bid-panel", 3000), await focus());
    if (!seen.bid) {
      seen.bid = true;
      check("...on the lowest bid, with its stakes", /^Bid \d+, made plus/.test((await focus()).name), await focus());
      check("our bid is asked for in words", await until(() => heard(/Your turn to bid\..* Bid \d+ or more/), 6000));
      await shot("bid");
    }
    await go((at) => at.panel === "bid-panel");
    // 20 decides a quick match in one hand; the first hand goes as it comes
    if (game.handNumber > 1 && request.minBid <= 20) await go((at) => at.name.startsWith("Bid 20"), "ArrowRight");
    else if (request.minBid > 16) await go((at) => at.id === "bid-pass", "Shift+Tab");
    await press("Enter");
  } else if (request.kind === "trump") {
    check("the trump panel has the focus", await until(async () => (await focus()).panel === "trump-panel", 3000), await focus());
    seen.trump = true;
    await go((at) => at.panel === "trump-panel");
    await page.keyboard.press("ArrowRight");
    await shot("trump");
    await press("Enter");
  } else {
    if (game.handNumber === 1) {
      check("we hear that it is our turn", await until(async () => /Your turn\./.test((await said()).filter(({ id }) => id === "spoken-log").at(-1)?.text), 9000));
    }
    await must("the hand has the focus", await until(async () => (await focus()).panel === "hand-cards", 3000), await focus());
    const legal = await page.evaluate(() => window.__game.legalCards());
    const { order } = await page.evaluate(() => window.__game.arrangement());
    const cards = await handInTree();
    const { hand } = await state();
    const names = order.map((id) => nameOf(hand.find((card) => card.id === id)));
    if (!check("every card is a button, named, in the order shown", names.length === cards.length && names.every((name, i) => cards[i].name.startsWith(name)), cards.map(({ name }) => name))) {
      console.log(names);
    }
    const barred = cards.filter((_, i) => !legal.includes(order[i]));
    if (barred.length > 0) {
      check("a card that can't be played says so and why", barred.every(({ name, disabled }) => disabled && /can't be played: must/.test(name)), barred);
    }
    if (!audited && game.playedCards.length > 0) {
      audited = true;
      const words = await table();
      check("the trick, bid, trump and score can be read", /This trick: .+ of/.test(words) && /Bid: \d+, by/.test(words) && /Trump: /.test(words) && /Match: you/.test(words), words);
      if (game.trumpSuit === null) check("...and no trump we may not know", /Trump: face down/.test(words) && !/Trump: (hearts|spades|clubs|diamonds)/.test(words));
      await shot("play");
    }
    if (barred.length > 0 && !seen.refused) {
      seen.refused = true;
      const id = order.find((card) => !legal.includes(card));
      await go((at) => at.card === id, "ArrowRight", 9);
      await go((at) => at.card === id, "ArrowLeft", 9);
      const before = (await said()).length;
      await press("Enter");
      check("pressing it plays nothing, and says why", (await until(async () => (await said()).slice(before).some(({ text }) => /Must/.test(text)), 6000)) && (await state()).hand.length === hand.length);
      await shot("refused");
    }
    if (!arranged && hand.length >= 6) {
      arranged = true;
      await go((at) => at.id === "arrange-button");
      await press("Enter");
      await go((at) => at.name.startsWith("Place them"), "ArrowDown");
      await press("Enter");
      check("placing cards by hand starts in the hand", await until(async () => (await focus()).panel === "hand-cards", 2000), await focus());
      await page.keyboard.press("Home");
      const moved = (await focus()).card;
      await press("Enter");
      await page.keyboard.press("ArrowRight");
      await page.keyboard.press("ArrowRight");
      await press("Enter");
      const after = await page.evaluate(() => window.__game.arrangement());
      check("a card is moved with the arrow keys", after.order[2] === moved && after.mode === "custom", after.order);
      await press("Escape");
      check("Escape ends it", !(await page.evaluate(() => window.__game.arrangement().arranging)));
      await go((at) => at.panel === "hand-cards", "Shift+Tab");
    }
    if (!(await page.evaluate(() => document.getElementById("expose-button").classList.contains("hidden"))) && !seen.reveal) {
      seen.reveal = true;
      check("the reveal is offered in words", await until(() => heard(/You can reveal the trump/), 6000));
      await go((at) => at.id === "expose-button", "Tab", 4);
      await press("Enter");
      check("...and the trump is said when it is up", await until(() => heard(/revealed the trump: (hearts|spades|clubs|diamonds)/), 8000));
      return;
    }
    if (game.handNumber === 1 && hand.length === 3) {
      // our time is left to run down, to its last 10 seconds
      const before = (await said()).length;
      const urgent = async () => (await said()).slice(before).filter(({ id }) => id === "spoken-now");
      check("time running out is said", await until(async () => (await urgent()).length > 0, 32_000), await urgent());
      await sleep(3000);
      check("...once, not every second", (await urgent()).length === 1 && /^\d+ seconds left$/.test((await urgent())[0].text), await urgent());
    }
    await go((at) => legal.includes(at.card), "Home", 1);
    await go((at) => legal.includes(at.card), "ArrowRight", 9);
    check("the focus is marked", (await focus()).marked);
    await press("Enter");
    await until(async () => (await state()).hand.length < hand.length, 2000);
    if (hand.length > 1) check("after a card the focus stays in the hand", (await focus()).panel === "hand-cards", await focus());
  }
  await until(async () => (await state()).pendingRequest !== request && JSON.stringify((await state()).pendingRequest) !== JSON.stringify(request), 1500);
}

for (const end = Date.now() + 12 * 60_000; Date.now() < end; await sleep(100)) {
  const game = await state();
  if (game.phase === "finished") break;
  if (await page.evaluate(() => !document.getElementById("abandon-panel").classList.contains("hidden"))) {
    if (seen.vote) continue;
    seen.vote = true;
    check("the vote has the focus", await until(async () => (await focus()).panel === "abandon-panel", 3000), await focus());
    check("...and is said", await until(() => heard(/Fred abandoned the match\. Replace them with a bot, or end the match\?/), 8000));
    await go((at) => at.id === "replace-bot");
    await press("Enter");
    continue;
  }
  if (game.phase === "hand-finished") {
    if (!(await page.evaluate(() => !document.getElementById("next-hand").classList.contains("hidden")))) continue;
    if (!seen.next) {
      seen.next = true;
      check("Next hand has the focus", await until(async () => (await focus()).id === "next-hand", 3000), await focus());
      await shot("hand-result");
    }
    await press("Enter");
    await until(async () => (await state()).phase !== "hand-finished", 8000);
    if (game.handNumber === 1) {
      clearInterval(friendPlays);
      await friend.context().close();
    }
    continue;
  }
  if (game.pendingRequest) await answer(game.pendingRequest, game);
}
clearInterval(friendPlays);
await must("the match is played to its end", (await state()).phase === "finished");
check("the result is said", await until(() => heard(/You (win|lost) the match: you .+, them/), 10_000));
check("the result has the focus", await until(async () => (await focus()).panel === "result-panel", 3000), await focus());
await shot("result");

// --- what was said
const all = await said();
console.log(all.map(({ id, text }) => `   ${id === "spoken-now" ? "!" : " "} ${text}`).join("\n"));
const results = all.flatMap(({ text }) => text.match(/Hand over\. .+? bid \d+ and took \d+: (made|set)\. Match: you/g) ?? []).length;
const tricks = all.flatMap(({ text }) => text.match(/takes? the trick|The last trick has no points/g) ?? []).length;
const { handNumber } = await state();
check("who took each trick is said, once", tricks === 8 * handNumber, `${tricks} in ${handNumber} hands`);
const turns = all.flatMap(({ text }) => text.match(/Your turn\. /g) ?? []).length;
check("each hand's result is said, once", results === handNumber, results);
// one answered before its turn to be said is left out
check("our turns are said", turns >= 8, turns);
check("cards are said, and by whom", all.some(({ text }) => /\w+: (Jack|Queen|King|Ace|\d+) of \w+\./.test(text)));
const log = all.filter(({ id }) => id === "spoken-log");
const hurried = log.filter(({ at }, i) => i > 0 && at - log[i - 1].at < 500 + Math.min(80, log[i - 1].text.length) * 50 - 100);
check("nothing is said before the last piece could be read", hurried.length === 0, hurried);
check("we were asked to bid, and chose a trump or watched one chosen", seen.bid && (seen.trump || (await heard(/The trump is chosen, face down/))));
check("a friend who left was voted on", seen.vote || handNumber === 1);

// --- leaving, from a second match
await go((at) => at.id === "go-home");
await press("Enter");
await page.waitForFunction(() => window.__game?.state().phase === "idle");
await sleep(500);
await go((at) => at.id === "play-online");
await press("Enter");
check("the search has the focus", await until(async () => (await focus()).panel === "search-panel", 4000), await focus());
await go((at) => at.id === "search-bots-now");
await press("Enter");
await must("a match against bots starts", await until(async () => (await state()).hand.length >= 4, 40_000));
await until(async () => (await state()).pendingRequest !== null, 40_000);
await sleep(500);
await go((at) => at.id === "menu-button", "Shift+Tab");
await press("Enter");
check("the menu opens on its first item", await until(async () => (await focus()).panel === "menu-panel", 2000), await focus());
await go((at) => at.id === "menu-help", "ArrowDown", 6);
await press("Enter");
check("How to play has the focus", await until(async () => (await focus()).id === "help-title", 2000), await focus());
await shot("help");
await press("Escape");
await sleep(300);
const back = await focus();
check("...and gives it back to the game", back.id === "menu-button" || ["bid-panel", "hand-cards"].includes(back.panel), back);
await go((at) => at.id === "menu-button", "Shift+Tab");
await press("Enter");
await go((at) => at.id === "leave-match", "ArrowUp", 6);
await press("Enter");
check("leaving asks first, in words", await until(() => heard(/Press again to leave/), 6000));
await press("Enter");
check("...and leaves", await until(async () => (await state()).phase === "idle", 5000));
check("the start screen has the focus", await until(async () => (await focus()).panel === "start-screen", 3000), await focus());

// --- the connection goes, and comes back
let cut = false;
const sockets = [];
const gamePort = new URL(URL_).searchParams.get("port"); // not vite's own socket: without it the page reloads
await page.routeWebSocket((url) => url.port === gamePort, (socket) => {
  if (cut) return void socket.close();
  socket.connectToServer();
  sockets.push(socket);
});
await page.reload();
await page.waitForFunction(() => window.__game);
await go((at) => at.id === "friends-button");
await press("Enter");
await go((at) => at.id === "create-button");
await press("Enter");
await must("another table opens", await until(async () => (await state()).phase === "lobby"));
await sleep(1500);
cut = true;
await Promise.all(sockets.map((socket) => socket.close()));
check("losing the connection is said", await until(() => heard(/Connection lost\. Your seat is kept/), 15_000), (await said()).slice(-3));
check("...and has the focus", await until(async () => (await focus()).panel === "reconnect-panel", 4000), await focus());
await sleep(8000); // some more tries
check("...once, however many tries it takes", (await said()).filter(({ text }) => /Connection lost/.test(text)).length === 1);
cut = false;
check("back at the table, so is the focus", await until(async () => (await focus()).panel === "lobby-panel", 30_000), await focus());
console.log((await said()).map(({ text }) => `     ${text}`).join("\n"));

check("no page errors", problems.length === 0, problems);
await finish();
