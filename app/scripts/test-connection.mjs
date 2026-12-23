// The page on a bad network, in two tabs, and with things going wrong: every check goes through a proxy that can
// hang up, go silent or be slow, as a phone's network does.
//   leave    "Abandon the match" pressed offline is kept, also over a reload, and can't touch a later match
//   opening  a button pressed while still connecting works once connected; the last one wins
//   error    an error while handling a message is reported, and the table comes back; not for ever
//   silent   a connection that dies without a word is noticed, and so is one that never opens
//   lobby    a drop or a reload at a friends' table leads back to it; who is away; a table closed meanwhile
//   tabs     a second tab takes over, the first says so and takes the seat back only when told to
//   refused  a card the server refuses comes back to the hand
//   webgl    no 3D graphics is said before the player is seated, and losing it in a match is too
// With a second URL, of a server with short limits (RECONNECT-GRACE=4 BID-SECONDS=13 TRUMP-SECONDS=13
// TURN-SECONDS=13 NEXT-HAND-SECONDS=14), also:
//   vote     the vote on a lost seat is still there after a reload, and closes when the player is back
//   clocks   bid, trump and next hand count down, and the server's pick for us is said
// Usage: [HOLD=10] [ONLY=leave,tabs] [SIZE=390x844] node scripts/test-connection.mjs [url] [short-limits url]
// HOLD: the server's LOBBY-HOLD-SECONDS, to see a table close. PROXY_PORT: first port for the proxies (default: any).
// Screenshots land in OUT, by default /tmp/game-shots-connection.
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";
import net from "node:net";

const URL_MAIN = process.argv[2] ?? "http://localhost:5173/";
const URL_SHORT = process.argv[3];
const SHOTS = process.env.OUT ?? "/tmp/game-shots-connection";
const ONLY = process.env.ONLY?.split(",");
const [width, height] = (process.env.SIZE ?? "1280x800").split("x").map(Number);
let nextPort = Number(process.env.PROXY_PORT ?? 0);
mkdirSync(SHOTS, { recursive: true });

const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});

const failures = [];
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const check = (label, ok, got = "") => {
  console.log(`${ok ? "ok" : "FAIL"} — ${label}${got === "" ? "" : ` (${typeof got === "string" ? got : JSON.stringify(got)})`}`);
  if (!ok) failures.push(label);
};

// mode: pass, refuse (hang up at once) or silent (nothing gets through, and nobody is told).
// delay: milliseconds before a new connection gets through. sent: what the pages said, unmasked.
async function proxyTo(url) {
  const target = Number(new URL(url).searchParams.get("port") ?? 8081);
  const proxy = { mode: "pass", delay: 0, sockets: new Set(), connections: 0 };
  const server = net.createServer((client) => {
    proxy.connections++;
    proxy.sockets.add(client);
    client.on("error", () => {});
    if (proxy.mode === "refuse") return client.destroy();
    client.pause();
    if (proxy.mode === "silent") return;
    setTimeout(() => {
      const upstream = net.connect(target, "localhost");
      upstream.on("error", () => client.destroy());
      const pass = () => proxy.mode !== "silent";
      client.on("data", (data) => pass() && upstream.write(data));
      upstream.on("data", (data) => pass() && client.write(data));
      client.on("close", () => pass() && upstream.destroy());
      upstream.on("close", () => pass() && client.destroy());
      client.resume();
    }, proxy.delay);
  });
  await new Promise((resolve) => server.listen(nextPort ? nextPort++ : 0, resolve));
  proxy.cut = () => {
    for (const socket of proxy.sockets) socket.destroy();
    proxy.sockets.clear();
  };
  const page = new URL(url);
  page.searchParams.set("port", String(server.address().port));
  proxy.url = page.href;
  proxy.close = () => {
    proxy.cut();
    server.close();
  };
  return proxy;
}

const newContext = () => browser.newContext({ viewport: { width, height } });
async function open(url, context, prepare) {
  const page = await (context ?? (await newContext())).newPage();
  page.problems = [];
  page.on("pageerror", (error) => page.problems.push(String(error)));
  if (prepare) await prepare(page);
  await page.goto(url);
  await page.waitForFunction(() => window.__game);
  return page;
}
const state = (page) =>
  page.evaluate(() => {
    const m = window.__game.state();
    return {
      phase: m.phase,
      pending: m.pendingRequest?.kind ?? null,
      hand: m.hand.map((card) => card.id),
      room: m.roomName,
      isHost: m.isHost,
      members: m.members.length,
      played: m.tricks + m.theirTricks,
      trump: m.trumpSuit,
    };
  });
const phase = (page, phases, timeout = 20_000) =>
  page.waitForFunction((wanted) => wanted.includes(window.__game?.state().phase), phases, { timeout }).then(() => true, () => false);
const IN_HAND = ["bidding", "choosing-trump", "playing", "trick-reveal"];
const shows = (page, selector, timeout = 15_000) =>
  page.waitForSelector(selector, { state: "visible", timeout }).then(() => true, () => false);
const text = (page, selector) => page.evaluate((s) => document.querySelector(s)?.textContent.trim() ?? "", selector);
const status = (page) => text(page, "#status-line");
const says = (page, words, timeout = 10_000) =>
  page
    .waitForFunction((w) => document.getElementById("status-line").textContent.toLowerCase().includes(w.toLowerCase()), words, { timeout })
    .then(() => true, () => false);
const shot = async (page, name) => {
  await page.waitForTimeout(700);
  await page.screenshot({ path: `${SHOTS}/${name}-${width}x${height}.png` });
};
const act = (page) =>
  page.evaluate(() => {
    const game = window.__game;
    const request = game.state().pendingRequest;
    if (request?.kind === "bid") (request.minBid ?? 16) <= 16 ? game.bid(16) : game.pass();
    if (request?.kind === "trump") game.trump("hearts");
    if (request?.kind === "play" && game.legalCards()[0]) game.play(game.legalCards()[0]);
  });
// plays on until the test is true
async function playUntil(pages, test, timeout = 90_000) {
  const end = Date.now() + timeout;
  while (Date.now() < end) {
    if (await test()) return true;
    for (const page of [pages].flat()) await act(page);
    await sleep(300);
  }
  return false;
}
async function table(page, name) {
  await page.evaluate((n) => window.__game.createTable(n, 6), name);
  await phase(page, ["lobby"]);
}
async function start(page) {
  for (let members = (await state(page)).members; members < 4; members++) {
    await page.evaluate(() => window.__game.addBot());
    await page.waitForFunction((n) => window.__game.state().members.length === n, members + 1, { timeout: 10_000 });
  }
  await page.evaluate(() => window.__game.startGame());
  return phase(page, IN_HAND);
}
async function botMatch(page, name) {
  await table(page, name);
  await start(page);
}

const checks = {
  async leave() {
    const proxy = await proxyTo(URL_MAIN);
    const page = await open(proxy.url);
    await botMatch(page, "Asha");
    const old = (await state(page)).room;
    proxy.mode = "refuse";
    proxy.cut();
    check("offline: the holding screen shows", await shows(page, "#reconnect-panel:not(.hidden)"));
    await shot(page, "leave-offline");
    await page.click("#reconnect-abandon");
    check("offline: abandoning leads to the start screen", await shows(page, "#start-screen"));
    await shot(page, "leave-start");
    await page.goto("about:blank"); // the reload, with the network still down
    await page.goto(proxy.url);
    await page.waitForFunction(() => window.__game);
    proxy.mode = "pass";
    await page.fill("#player-name", "Asha");
    await page.click("#friends-button");
    await page.click("#create-button");
    const seated = await phase(page, ["lobby", ...IN_HAND], 25_000);
    await sleep(1500);
    const now = await state(page);
    check("back online: Create table opens a table, not the old match", seated && now.phase === "lobby", now);
    if (now.phase === "lobby") {
      await start(page);
      const second = (await state(page)).room;
      proxy.cut();
      await shows(page, "#reconnect-panel:not(.hidden)", 3000);
      const back = await phase(page, IN_HAND, 20_000);
      check("a drop in the next match leads back to that one", back && (await state(page)).room === second, { old, second });
    }
    await page.context().close();
    proxy.close();
  },

  async opening() {
    const proxy = await proxyTo(URL_MAIN);
    proxy.delay = 3000;
    const page = await open(proxy.url);
    await page.fill("#player-name", "Asha");
    await page.click("#standings-button");
    await sleep(300);
    await page.evaluate(() => document.getElementById("leaderboard-close").click());
    await page.click("#play-online");
    await sleep(300);
    check("Play online shows the search at once", await page.isVisible("#search-panel"));
    await sleep(7000);
    check("...and is searching once connected", (await state(page)).phase === "searching" || ["lobby", ...IN_HAND].includes((await state(page)).phase), (await state(page)).phase);
    await shot(page, "opening-search");
    await page.context().close();

    const other = await open(proxy.url);
    await other.fill("#player-name", "Ravi");
    await other.click("#standings-button");
    await other.evaluate(() => document.getElementById("leaderboard-close").click());
    await other.click("#friends-button");
    await other.click("#create-button");
    await sleep(1200);
    await shot(other, "opening-create");
    check("Create table while connecting never shows an empty table",
      (await other.isVisible("#reconnect-panel")) || (await other.isVisible("#lobby-panel")));
    check("...and opens it once connected", await phase(other, ["lobby"], 12_000), (await state(other)).phase);
    await other.context().close();
    proxy.close();
  },

  async error() {
    const page = await open(URL_MAIN);
    await botMatch(page, "Asha");
    await page.waitForFunction(() => window.__game.state().pendingRequest, null, { timeout: 40_000 });
    const breakNext = (times) =>
      page.evaluate((n) => {
        window.__left = n;
        if (window.__threw !== undefined) return;
        window.__threw = 0;
        Error.stackTraceLimit = 200; // to tell a message being handled from a button being pressed
        const own = Object.getOwnPropertyDescriptor(Node.prototype, "textContent");
        Object.defineProperty(Node.prototype, "textContent", {
          ...own,
          set(value) {
            const { stack } = new Error();
            const handling = /GameSession/.test(stack) && /runLoop/.test(stack) && !/startOver/.test(stack);
            if (window.__left > 0 && handling) {
              window.__left--;
              window.__threw++;
              throw new Error("made to fail");
            }
            own.set.call(this, value);
          },
        });
      }, times);
    await breakNext(1);
    await act(page);
    await page.waitForFunction(() => window.__threw > 0, null, { timeout: 20_000 }).catch(() => {});
    const failed = await page.evaluate(() => window.__threw);
    const { played } = await state(page);
    check("an error was made to happen", failed === 1, failed);
    check("the match plays on after it", await playUntil(page, async () => (await state(page)).played >= played + 2, 45_000), await state(page));
    check("it was reported", page.problems.some((p) => p.includes("made to fail")), page.problems);

    await breakNext(1_000_000);
    await act(page);
    const stopped = await shows(page, "#notice:not(.hidden)", 60_000);
    const told = await page.evaluate(() => window.__threw);
    await sleep(6000);
    check("an error that keeps coming back stops, and says so", stopped && (await page.evaluate(() => window.__threw)) === told, told);
    await breakNext(0);
    await shot(page, "error-repeating");
    if (stopped) {
      await page.click("#notice-main");
      check("loading again brings the match back", await phase(page, IN_HAND, 20_000));
    }
    await page.context().close();
  },

  async silent() {
    const proxy = await proxyTo(URL_MAIN);
    const page = await open(proxy.url);
    await botMatch(page, "Asha");
    await sleep(2000);
    const noticed = async (from) => {
      const seen = await shows(page, "#reconnect-panel:not(.hidden)", 60_000);
      return seen ? (Date.now() - from) / 1000 : Infinity;
    };
    proxy.mode = "silent";
    let from = Date.now();
    const alone = await noticed(from);
    check("a connection that goes silent in a match is noticed within 21 s", alone < 21, `${alone.toFixed(1)} s`);
    proxy.mode = "pass";
    check("...and the match comes back", await phase(page, IN_HAND, 25_000));
    await sleep(500);
    proxy.mode = "silent";
    from = Date.now();
    await page.evaluate(() => {
      window.dispatchEvent(new Event("online"));
      document.dispatchEvent(new Event("visibilitychange"));
    });
    const back = await noticed(from);
    check("...within 6 s of coming back to the page", back < 6, `${back.toFixed(1)} s`);
    await page.context().close();

    const fresh = await open(proxy.url);
    from = Date.now();
    const before = proxy.connections;
    await fresh.evaluate(() => window.__game.playOnline("Asha"));
    while (proxy.connections < before + 2 && Date.now() - from < 45_000) await sleep(100);
    const again = proxy.connections >= before + 2 ? (Date.now() - from) / 1000 : Infinity;
    check("a connection that never opens is given up for a new one within 11 s", again < 11, `${again.toFixed(1)} s`);
    check("...and after a few the player is told", await says(fresh, "Can't reach the game", 40_000), await status(fresh));
    await shot(fresh, "silent-told");
    await fresh.context().close();
    proxy.close();
  },

  async lobby() {
    const proxy = await proxyTo(URL_MAIN);
    const host = await open(proxy.url);
    await table(host, "Asha");
    const { room } = await state(host);
    const guest = await open(URL_MAIN);
    await guest.evaluate((r) => window.__game.joinByLink("Ravi", r), room);
    await phase(guest, ["lobby"]);
    for (let i = 0; i < 2; i++) await host.evaluate(() => window.__game.addBot()).then(() => sleep(500));

    proxy.mode = "refuse";
    proxy.cut();
    check("the host's page says it's on the way back", await shows(host, "#reconnect-panel:not(.hidden)", 6000));
    await shot(host, "lobby-host-dropped");
    const away = await shows(guest, "#seat-list .away-seat", 6000);
    check("the guest sees who is away", away, await text(guest, "#seat-list"));
    await shot(guest, "lobby-away");
    proxy.mode = "pass";
    check("the host is back at the same table, as the host",
      (await phase(host, ["lobby"], 12_000)) && (await state(host)).isHost && (await state(host)).room === room, await state(host));
    await sleep(800);
    check("...and no longer away", !(await guest.$("#seat-list .away-seat")));
    await host.reload();
    await host.waitForFunction(() => window.__game);
    check("a reload leads back too", (await phase(host, ["lobby"], 12_000)) && (await state(host)).isHost, await state(host));

    // the guest goes: reload under a dead network
    const guestProxy = await proxyTo(URL_MAIN);
    guestProxy.mode = "refuse";
    await guest.goto(guestProxy.url);
    await shows(host, "#seat-list .away-seat", 6000);
    await host.evaluate(() => window.__game.startGame());
    check("a refused start says who is missing", await says(host, "Ravi is away", 4000), await status(host));
    await shot(host, "lobby-start-refused");
    guestProxy.mode = "pass";
    check("a guest's reload leads back to the table", await phase(guest, ["lobby"], 12_000), await state(guest));
    check("...and the start goes through", await start(host));
    await host.context().close();
    await guest.context().close();

    if (process.env.HOLD) {
      const owner = await open(proxy.url);
      await table(owner, "Asha");
      proxy.mode = "refuse";
      proxy.cut();
      await sleep(Number(process.env.HOLD) * 1000 + 3000);
      proxy.mode = "pass";
      check("a table that closed meanwhile says so", await says(owner, "closed while you were away", 10_000), await status(owner));
      await shot(owner, "lobby-closed");
      await owner.context().close();
    }
    proxy.close();
    guestProxy.close();
  },

  async tabs() {
    const context = await newContext();
    const first = await open(URL_MAIN, context);
    await botMatch(first, "Asha");
    await first.waitForFunction(() => window.__game.state().pendingRequest, null, { timeout: 30_000 });
    const second = await open(URL_MAIN, context);
    check("a second tab takes the match over", await phase(second, IN_HAND));
    check("the first says where it's played", await shows(first, "#notice:not(.hidden)", 6000), await text(first, "#notice-title"));
    await first.bringToFront();
    await shot(first, "tabs-replaced");
    let reopened = 0;
    first.on("websocket", () => reopened++);
    second.on("websocket", () => reopened++);
    await sleep(15_000);
    check("the tabs don't fight over the seat", reopened === 0 && !(await second.isVisible("#notice")), `${reopened} new connections in 15 s`);
    if (await first.isVisible("#notice-main")) await first.click("#notice-main");
    check("Play here takes the match back", (await phase(first, IN_HAND)) && (await shows(second, "#notice:not(.hidden)", 6000)));
    await context.close();

    const lobby = await newContext();
    const one = await open(URL_MAIN, lobby);
    await table(one, "Ravi");
    const { room } = await state(one);
    const two = await open(URL_MAIN, lobby);
    check("a second tab takes a waiting table over", (await phase(two, ["lobby"])) && (await state(two)).room === room);
    check("...and the first says so", await shows(one, "#notice:not(.hidden)", 6000));
    await two.close();
    await one.bringToFront();
    if (await one.isVisible("#notice-main")) await one.click("#notice-main");
    check("Play here goes back to that table", (await phase(one, ["lobby"])) && (await state(one)).room === room, await state(one));
    await lobby.close();
  },

  async refused() {
    const context = await newContext();
    // the server answers our card with a refusal, as for a card it doesn't allow
    let refuse = false;
    await context.routeWebSocket(/localhost/, (page) => {
      const server = page.connectToServer();
      server.onMessage((message) => page.send(message));
      page.onMessage((message) => {
        if (!refuse || !String(message).startsWith("(card-played")) return server.send(message);
        refuse = false;
        page.send("(error invalid-card)");
      });
    });
    const page = await open(URL_MAIN, context);
    await botMatch(page, "Asha");
    await playUntil(page, async () => (await state(page)).pending === "play" && (await state(page)).phase === "playing");
    await sleep(500);
    const before = await state(page);
    refuse = true;
    const card = await page.evaluate(() => {
      const [id] = window.__game.legalCards();
      window.__game.play(id);
      return id;
    });
    await sleep(2500);
    const after = await state(page);
    check("the refused card is back in the hand", after.hand.includes(card) && after.hand.length === before.hand.length, [before.hand.length, after.hand.length]);
    check("...and it's still our turn", after.pending === "play", after.pending);
    await shot(page, "refused");
    check("the hand plays on", await playUntil(page, async () => (await state(page)).hand.length < before.hand.length - 1, 40_000));
    await context.close();
  },

  async webgl() {
    const none = await open(URL_MAIN, null, (page) =>
      page.addInitScript(() => {
        const own = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function (kind, ...rest) {
          return /webgl/.test(kind) && !window.__graphics ? null : own.call(this, kind, ...rest);
        };
      })
    );
    await none.fill("#player-name", "Asha");
    await none.click("#play-online");
    check("without 3D graphics the player is told, not seated",
      (await shows(none, "#notice:not(.hidden)", 6000)) && (await state(none)).phase === "idle", (await state(none)).phase);
    await shot(none, "webgl-none");
    if (await none.isVisible("#notice-main")) {
      await none.evaluate(() => (window.__graphics = true));
      await none.click("#notice-main");
      check("Try again goes on when it works", await phase(none, ["searching", ...IN_HAND]));
    }
    await none.context().close();

    const page = await open(URL_MAIN);
    await botMatch(page, "Asha");
    const lose = () =>
      page.evaluate(() => {
        const table = document.querySelector("canvas");
        window.__lost = table.getContext("webgl2").getExtension("WEBGL_lose_context");
        window.__lost.loseContext();
      });
    await lose();
    check("losing the picture in a match is said", await shows(page, "#notice:not(.hidden)", 8000));
    await shot(page, "webgl-lost");
    await page.evaluate(() => window.__lost.restoreContext());
    await sleep(1000);
    check("...and unsaid when it's back", !(await page.isVisible("#notice")));
    await shot(page, "webgl-restored");
    await page.context().close();
  },

  async vote() {
    if (!URL_SHORT) return;
    const proxy = await proxyTo(URL_SHORT);
    const stays = await open(URL_SHORT);
    await table(stays, "Asha");
    const { room } = await state(stays);
    const drops = await open(proxy.url);
    await drops.evaluate((r) => window.__game.joinByLink("Ravi", r), room);
    await phase(drops, ["lobby"]);
    // someone else to vote: a match nobody is left at ends
    const other = await open(URL_SHORT);
    await other.evaluate((r) => window.__game.joinByLink("Meera", r), room);
    await phase(other, ["lobby"]);
    await start(stays);
    proxy.mode = "refuse";
    proxy.cut();
    check("the vote on a lost seat opens", await shows(stays, "#abandon-panel:not(.hidden)", 15_000));
    await stays.reload();
    await stays.waitForFunction(() => window.__game);
    check("it is still there after a reload", await shows(stays, "#abandon-panel:not(.hidden)", 15_000), await text(stays, "#abandon-text"));
    await shot(stays, "vote-after-reload");
    proxy.mode = "pass";
    const closed = await stays.waitForSelector("#abandon-panel", { state: "hidden", timeout: 20_000 }).then(() => true, () => false);
    check("the player coming back closes it", closed && (await says(stays, "Ravi is back", 3000)), await status(stays));
    proxy.mode = "refuse";
    proxy.cut();
    await shows(stays, "#abandon-panel:not(.hidden)", 15_000);
    for (const voter of [stays, other]) await voter.evaluate(() => window.__game.resolveAbandon("replace"));
    await sleep(1500);
    proxy.mode = "pass";
    check("a player whose seat a bot took is told", await says(drops, "a bot took your seat", 15_000), await status(drops));
    await shot(drops, "vote-bot-took-seat");
    for (const page of [stays, other, drops]) await page.context().close();
    proxy.close();
  },

  async clocks() {
    if (!URL_SHORT) return;
    // whose bid comes first is up to the deal, so a few tables may be needed to win one
    const seen = { bid: null, bidDone: null, trump: null, trumpDone: null };
    const clock = (page) => page.evaluate(() => document.getElementById("status-line").dataset.clock ?? null);
    const watch = async (page, kind) => {
      const words = [];
      const seconds = new Set();
      const before = await text(page, "#table-moment"); // keeps its last words, maybe of an earlier turn's end
      const end = Date.now() + 20_000;
      while (Date.now() < end) {
        const left = await clock(page);
        if (left !== null && !seconds.has(left) && seconds.add(left).size === 2) await page.screenshot({ path: `${SHOTS}/clocks-${kind}-${width}x${height}.png` });
        const moment = await text(page, "#table-moment");
        if (moment !== before && moment.includes("Time's up")) {
          words.push(moment);
          await page.waitForTimeout(400);
          await page.screenshot({ path: `${SHOTS}/clocks-${kind}-done-${width}x${height}.png` });
          break;
        }
        await sleep(100);
      }
      return { seconds: [...seconds], words: words.join() };
    };
    for (let round = 0; round < 6 && !(seen.bid && seen.trump); round++) {
      const page = await open(URL_SHORT);
      await botMatch(page, "Asha");
      const end = Date.now() + 60_000;
      while (Date.now() < end && !(seen.bid && seen.trump)) {
        const now = await state(page);
        if (now.phase === "playing") break;
        if (now.pending === "bid" && !seen.bid) seen.bid = await watch(page, "bid");
        else if (now.pending === "bid") {
          await page.evaluate(() => window.__game.bid(Math.min(28, window.__game.state().pendingRequest.minBid ?? 16)));
        } else if (now.pending === "trump" && !seen.trump) seen.trump = await watch(page, "trump");
        await sleep(200);
      }
      if (seen.trump) {
        check("the trump the server chose shows, and its panel is closed",
          (await state(page)).trump !== null && !(await page.isVisible("#trump-panel")), (await state(page)).trump);
      }
      await page.context().close();
    }
    check("a bid counts down, and the server's is said", seen.bid?.seconds.length > 1 && /passed|opened/.test(seen.bid.words), seen.bid);
    check("so does choosing the trump", seen.trump?.seconds.length > 1 && /is trump/.test(seen.trump.words), seen.trump);

    const host = await open(URL_SHORT);
    await table(host, "Asha");
    const { room } = await state(host);
    const guest = await open(URL_SHORT);
    await guest.evaluate((r) => window.__game.joinByLink("Ravi", r), room);
    await phase(guest, ["lobby"]);
    await start(host);
    await playUntil([host, guest], async () => (await state(host)).phase === "hand-finished", 120_000);
    await shows(guest, "#result-panel:not(.hidden)", 20_000);
    const guestSaw = new Set();
    // the host's own countdown is called off: a snapshot shows the panel without one
    await host.reload();
    await host.waitForFunction(() => window.__game);
    await shows(host, "#next-hand:not(.hidden)", 10_000);
    const hostSaw = new Set();
    const end = Date.now() + 20_000;
    while (Date.now() < end && (await state(host)).phase === "hand-finished") {
      hostSaw.add(await text(host, "#next-hand"));
      guestSaw.add(await text(guest, "#result-wait"));
      if (hostSaw.size === 4) await shot(host, "clocks-next-hand");
      if (hostSaw.size === 5) await shot(guest, "clocks-next-hand-guest");
      await sleep(200);
    }
    check("the host sees the server's countdown to the next hand", [...hostSaw].filter((t) => /\(\d+\)/.test(t)).length > 3, [...hostSaw]);
    check("...and so does a guest", [...guestSaw].filter((t) => /\d$/.test(t)).length > 3, [...guestSaw]);
    check("the server deals it", await phase(host, IN_HAND, 5000), await status(host));
    await host.context().close();
    await guest.context().close();
  },
};

for (const [name, run] of Object.entries(checks)) {
  if (ONLY && !ONLY.includes(name)) continue;
  console.log(`\n${name}`);
  try {
    await run();
  } catch (error) {
    check(`${name} ran to its end`, false, String(error).slice(0, 200));
    for (const context of browser.contexts()) await context.close();
  }
}
await browser.close();
if (failures.length) {
  console.error(`\n${failures.length} failed:\n  ${failures.join("\n  ")}`);
  process.exit(1);
}
console.log("\nPASS");
process.exit(0);
