// Text against cards, while the table moves. Real matches against bots are played at several window sizes, and
// every ~80 ms, through the deal, each card's flight to the trick, the trick's collection and every prompt,
// toast, emote and result panel, the page is measured: the box of every piece of text that can be seen, and the
// on-screen outline of every card (the hand, the trick, a trick on its way to its winner). Text may not lie on a
// card, nor on other text.
//
//   node scripts/test-text-clearance.mjs "http://localhost:5179/?port=8082"
//
//   SIZES=1280x800,390x844   only these sizes
//   HANDS=2                  hands played at each size (default 2)
//   PARALLEL=3               sizes played at once, each its own table (default 3)
//   SLACK=3                  how deep, in px, an overlap must be to count (default 3)
//   OUT=<dir>                one shot per distinct overlap, and report.json (default /tmp/game-shots-text)
//   STRICT=1                 count the bid panel's overlaps too (it is being redesigned: they are listed apart)
//   MOMENTS=1                also shoot each kind of moment once per size, overlap or not (deal, flight, outcome,
//                            collection, table note, emote, prompts, result), to compare before and after
//
// Phones (the shorter side 430 or less) are emulated as phones: touch, isMobile, a 3x screen. Before the match
// each size also checks the start screen, the friends step, the search screen and the lobby; during it, the
// menu and the result panel: no words on other words, none cut off, and no sideways scroll.
//
// Exits non-zero on any overlap, or on console errors.
import { chromium } from "playwright";
import { existsSync, mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";

const URL = process.argv[2] ?? "http://localhost:5173/";
if (!/^http:\/\/(localhost|127\.0\.0\.1)[:/]/.test(URL)) throw new Error("this plays matches: local servers only");
const OUT = process.env.OUT ?? "/tmp/game-shots-text";
mkdirSync(OUT, { recursive: true });
const HANDS = Number(process.env.HANDS ?? 2);
const PARALLEL = Number(process.env.PARALLEL ?? 3);
const SLACK = Number(process.env.SLACK ?? 3);
const SAMPLE_MS = 80;

const parseSize = (text) => {
  const [width, height] = text.split("x").map(Number);
  return { width, height };
};
// Phones first: they are emulated as phones (touch, a 3x screen), the rest are desktop windows.
const SIZES = (process.env.SIZES ?? "360x640,375x667,390x844,412x915,430x932,667x375,844x390,1280x800,1440x900,1024x600")
  .split(",")
  .map(parseSize);
const sizeName = ({ width, height }) => `${width}x${height}`;

const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  // A Mac's Chrome has a GPU to use, and no WebGL at all if told to use SwiftShader.
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});

// ------------------------------------------------------------------ measuring (runs in the page)

function measure(slack) {
  const $ = (selector) => document.querySelector(selector);
  const $$ = (selector) => [...document.querySelectorAll(selector)];
  const box = (rect) => ({ left: rect.left, top: rect.top, right: rect.right, bottom: rect.bottom });
  const textBox = (el) => {
    const range = document.createRange();
    range.selectNodeContents(el);
    return box(range.getBoundingClientRect());
  };
  // A line's box runs from the font's ascent to its descent, well past the letters most fonts draw, so two
  // lines set close can "overlap" with their letters apart. Text against text uses the middle of the line.
  const inked = (rect) => {
    const trim = (rect.bottom - rect.top) * 0.18;
    return { ...rect, top: rect.top + trim, bottom: rect.bottom - trim };
  };
  // Seen at all: laid out, visible, and not faded out along its ancestors.
  const shown = (el) => {
    if (!(el instanceof Element) || el.getClientRects().length === 0 || el.closest(".unseen") !== null) return false;
    if (getComputedStyle(el).visibility !== "visible") return false;
    let opacity = 1;
    for (let node = el; node && node !== document.documentElement; node = node.parentElement) {
      opacity *= Number.parseFloat(getComputedStyle(node).opacity);
    }
    return opacity >= 0.05;
  };
  const game = window.__game;
  const state = game.state();
  const covered = [$("#start-screen"), $("#lobby-panel"), $("#search-panel"), $("#help-panel")].some(shown);

  const texts = [];
  const add = (name, group, rect, el = null) => {
    if (rect && rect.right - rect.left > 0.5 && rect.bottom - rect.top > 0.5) texts.push({ name, group, rect, el });
  };
  const addText = (name, group, el) => {
    if (el && shown(el) && el.textContent.trim()) {
      add(name, group, textBox(el), el);
      texts[texts.length - 1].ink = inked(texts[texts.length - 1].rect);
    }
  };
  const addBox = (name, group, el) => {
    if (el && shown(el)) add(name, group, box(el.getBoundingClientRect()), el);
  };

  if (!covered) {
    addText("status line", "status", $("#status-line"));
    // a result lies over a table whose seats have faded out under it
    const resultUp = $("#ui-layer").classList.contains("result-up");
    for (const seat of [1, 2, 3]) {
      const label = document.getElementById(`seat-label-${seat}`);
      if (resultUp || !shown(label)) continue;
      const group = `seat ${seat}`;
      addText(`seat ${seat} name`, group, label.querySelector(".player-copy"));
      addText(`seat ${seat} partner tag`, group, label.querySelector(".partner-tag"));
      const call = label.querySelector(".seat-action");
      if (call?.classList.contains("visible")) {
        if (call.classList.contains("pass")) addText(`seat ${seat} call`, group, call);
        else addBox(`seat ${seat} call`, group, call);
      }
      // a side seat playing says so under its name, as the name's own pseudo-element
      const copy = label.querySelector(".player-copy[data-turn]");
      if (copy && getComputedStyle(copy, "::after").content !== "none") {
        const rect = copy.getBoundingClientRect();
        const height = Number.parseFloat(getComputedStyle(copy, "::after").lineHeight) || 20;
        add(`seat ${seat} turn word`, group, { left: rect.left, right: rect.right, top: rect.bottom - height, bottom: rect.bottom });
      }
      // the turn word is a pseudo-element beside the ring
      if (label.hasAttribute("data-turn")) {
        const after = getComputedStyle(label, "::after");
        if (after.display !== "none" && after.content !== "none" && Number.parseFloat(after.opacity) > 0.05) {
          const labelRect = label.getBoundingClientRect();
          const left = labelRect.left + Number.parseFloat(after.left);
          const top = labelRect.top + Number.parseFloat(after.top);
          const width = Number.parseFloat(after.width);
          const height = Number.parseFloat(after.height);
          if (width > 0 && height > 0) {
            add(`seat ${seat} turn word`, group, { left, top, right: left + width, bottom: top + height });
          }
        }
      }
    }
    const ownCall = $("#seat-action-0");
    if (ownCall?.classList.contains("visible")) {
      if (ownCall.classList.contains("pass")) addText("own call", "own", ownCall);
      else addBox("own call", "own", ownCall);
    }
    addBox("score", "hud", $("#score-pips"));
    addBox("hand progress", "hud", $("#hand-progress"));
    addBox("contract", "hud", $("#contract-marks"));
    addText("contract owner", "hud", $("#contract-whose"));
    addBox("trick outcome", "outcome", $("#trick-outcome.visible"));
    addBox("table moment", "moment", $("#table-moment.visible"));
    addBox("reveal trump", "expose", $("#expose-button"));
    addBox("bid panel", "bid", $("#bid-panel"));
    addText("trump title", "trump", $("#trump-panel .panel-title"));
    $$("#trump-panel .suit-card").forEach((el, index) => addBox(`trump suit ${index}`, "trump", el));
    addBox("abandon panel", "abandon", $("#abandon-panel"));
    $$(".emote-bubble").forEach((el) => addBox(`emote ${el.dataset.emote ?? ""}`.trim(), "bubble", el));
    const result = $("#result-panel");
    if (shown(result)) {
      for (const child of result.children) {
        if (!shown(child) || !child.textContent.trim()) continue;
        if (child.tagName === "BUTTON") addBox(`result ${child.id}`, "result", child);
        else addText(`result ${child.id}`, "result", child);
      }
    }
  }

  const cards = covered ? [] : game.cardOutlines();

  // Separating axes: a rectangle, shrunk by the slack, against a convex outline.
  const rectHitsHull = (rect, hull) => {
    const r = { left: rect.left + slack, right: rect.right - slack, top: rect.top + slack, bottom: rect.bottom - slack };
    if (r.right <= r.left || r.bottom <= r.top || hull.length < 3) return false;
    const xs = hull.map((p) => p.x);
    const ys = hull.map((p) => p.y);
    if (Math.max(...xs) <= r.left || Math.min(...xs) >= r.right) return false;
    if (Math.max(...ys) <= r.top || Math.min(...ys) >= r.bottom) return false;
    const corners = [
      { x: r.left, y: r.top },
      { x: r.right, y: r.top },
      { x: r.right, y: r.bottom },
      { x: r.left, y: r.bottom },
    ];
    for (let i = 0; i < hull.length; i++) {
      const a = hull[i];
      const b = hull[(i + 1) % hull.length];
      const nx = b.y - a.y;
      const ny = a.x - b.x;
      const project = (p) => p.x * nx + p.y * ny;
      const hullMax = Math.max(...hull.map(project));
      const hullMin = Math.min(...hull.map(project));
      const rectMax = Math.max(...corners.map(project));
      const rectMin = Math.min(...corners.map(project));
      if (rectMin >= hullMax || rectMax <= hullMin) return false;
    }
    return true;
  };
  const depth = (a, b) => ({
    wide: Math.min(a.right, b.right) - Math.max(a.left, b.left),
    deep: Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top),
  });

  const cardName = (card) =>
    card.kind === "hand"
      ? "hand card"
      : card.kind === "collecting"
        ? "trick card being collected"
        : `played card (seat ${card.player})`;

  const overlaps = [];
  for (const text of texts) {
    for (const card of cards) {
      if (rectHitsHull(text.rect, card.points)) {
        overlaps.push({ a: text.name, b: cardName(card), aRect: text.rect, bHull: card.points, cardMoving: card.moving });
      } else if (card.shadow?.length && rectHitsHull(text.rect, card.shadow)) {
        overlaps.push({ a: text.name, b: "hand's shadow", aRect: text.rect, bHull: card.shadow, cardMoving: card.moving });
      }
    }
  }
  for (let i = 0; i < texts.length; i++) {
    for (let j = i + 1; j < texts.length; j++) {
      const a = texts[i];
      const b = texts[j];
      if (a.group === b.group && ["hud", "trump", "result", "bubble"].includes(a.group)) continue;
      if (a.el && b.el && (a.el.contains(b.el) || b.el.contains(a.el))) continue;
      const { wide, deep } = depth(a.ink ?? a.rect, b.ink ?? b.rect);
      if (wide > slack && deep > slack) overlaps.push({ a: a.name, b: b.name, aRect: a.rect, bRect: b.rect });
    }
  }

  // What the table is doing, for naming the moment.
  const anim = [];
  if (cards.some((card) => card.kind === "hand" && card.moving)) anim.push("hand moving");
  if (cards.some((card) => card.kind === "played" && card.moving)) anim.push("card flight");
  if (cards.some((card) => card.kind === "collecting")) anim.push("trick collection");
  if ($("#table-moment.visible")) anim.push(`moment "${$("#table-moment-title").textContent}"`);
  if ($("#trick-outcome.visible")) anim.push(`outcome "${$("#trick-outcome").textContent}"`);
  if ($$(".emote-bubble").length) anim.push("emote bubble");
  if (shown($("#result-panel"))) anim.push("result panel");

  // The page must not scroll sideways at any moment, mid-animation included: name what reaches past the edge.
  if (document.documentElement.scrollWidth > innerWidth) {
    const name = (el) => (el.id ? `#${el.id}` : `${el.tagName.toLowerCase()}.${[...el.classList].join(".")}`);
    const past = $$("body *").filter((el) => el.getBoundingClientRect().right > innerWidth + 0.5);
    const culprit = past.at(-1);
    overlaps.push({
      a: "page",
      b: `scrolls sideways (${document.documentElement.scrollWidth}px wide${culprit ? `, ${name(culprit)}` : ""})`,
      aRect: culprit ? box(culprit.getBoundingClientRect()) : { left: 0, top: 0, right: innerWidth, bottom: innerHeight },
    });
  }

  return {
    phase: state.phase,
    pending: state.pendingRequest,
    hand: state.hand.map((card) => card.id),
    handsPlayed: state.matchUs + state.matchThem,
    matchUs: state.matchUs,
    matchThem: state.matchThem,
    trumpSet: state.trumpSuit !== null,
    resultShown: shown($("#result-panel")),
    nextHandShown: shown($("#next-hand")),
    goHomeShown: shown($("#go-home")),
    status: $("#status-line")?.textContent ?? "",
    anim,
    overlaps,
  };
}

// A whole screen's words: none may land on another, run off the screen, or make the page scroll sideways.
// `root` is the screen in front (start screen, search, a panel); its text is all that is measured.
function screenCheck({ root, slack }) {
  const container = document.querySelector(root);
  const found = [];
  if (document.documentElement.scrollWidth > innerWidth + 1) {
    found.push({ a: "page", b: `scrolls sideways (${document.documentElement.scrollWidth}px wide)`, aRect: { left: 0, top: 0, right: innerWidth, bottom: innerHeight } });
  }
  if (!container) return found;
  const shown = (el) => {
    if (el.getClientRects().length === 0 || el.closest(".unseen") !== null || getComputedStyle(el).visibility !== "visible") return false;
    let opacity = 1;
    for (let node = el; node && node !== document.documentElement; node = node.parentElement) {
      opacity *= Number.parseFloat(getComputedStyle(node).opacity);
    }
    return opacity >= 0.05;
  };
  // what is scrolled out of a scrolling box (the start screen itself scrolls) isn't on the screen
  const clip = (el) => {
    for (let node = el.parentElement; node; node = node.parentElement) {
      const style = getComputedStyle(node);
      if (/(auto|scroll)/.test(style.overflowY + style.overflowX)) return node.getBoundingClientRect();
    }
    return { left: 0, top: 0, right: innerWidth, bottom: innerHeight };
  };
  const label = (el) => (el.id ? `#${el.id}` : `${el.closest("[id]") ? `#${el.closest("[id]").id} ` : ""}${el.tagName.toLowerCase()}`);
  const texts = [];
  const walker = document.createTreeWalker(container, NodeFilter.SHOW_TEXT);
  for (let node = walker.nextNode(); node; node = walker.nextNode()) {
    if (!node.nodeValue.trim() || !shown(node.parentElement)) continue;
    const range = document.createRange();
    range.selectNodeContents(node);
    for (const rect of range.getClientRects()) {
      if (rect.width < 1) continue;
      const trim = rect.height * 0.18; // the letters, not the font's whole ascent and descent (see measure)
      const ink = { left: rect.left, right: rect.right, top: rect.top + trim, bottom: rect.bottom - trim };
      const view = clip(node.parentElement);
      if (rect.bottom < view.top || rect.top > view.bottom) continue; // scrolled away
      texts.push({ el: node.parentElement, rect, ink, text: node.nodeValue.trim().slice(0, 24) });
      if (rect.left < -1 || rect.right > innerWidth + 1) {
        found.push({ a: `"${node.nodeValue.trim().slice(0, 24)}" (${label(node.parentElement)})`, b: "screen edge (cut off)", aRect: rect });
      }
    }
  }
  for (let i = 0; i < texts.length; i++) {
    for (let j = i + 1; j < texts.length; j++) {
      const a = texts[i];
      const b = texts[j];
      if (a.el === b.el) continue;
      const wide = Math.min(a.ink.right, b.ink.right) - Math.max(a.ink.left, b.ink.left);
      const deep = Math.min(a.ink.bottom, b.ink.bottom) - Math.max(a.ink.top, b.ink.top);
      if (wide > slack && deep > slack) {
        found.push({ a: `"${a.text}" (${label(a.el)})`, b: `"${b.text}" (${label(b.el)})`, aRect: a.rect, bRect: b.rect });
      }
    }
  }
  return found;
}

// Outlines the two pieces of an overlap, for its shot.
function highlight({ aRect, bRect, bHull }) {
  const svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
  svg.id = "__clearance-mark";
  svg.setAttribute("style", "position:fixed;inset:0;width:100vw;height:100vh;pointer-events:none;z-index:99999");
  const shape = (tag, attrs) => {
    const el = document.createElementNS("http://www.w3.org/2000/svg", tag);
    for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, v);
    svg.append(el);
  };
  const rect = (r, color) =>
    shape("rect", { x: r.left, y: r.top, width: r.right - r.left, height: r.bottom - r.top, fill: "none", stroke: color, "stroke-width": 2 });
  rect(aRect, "#e00");
  if (bRect) rect(bRect, "#06f");
  if (bHull) shape("polygon", { points: bHull.map((p) => `${p.x},${p.y}`).join(" "), fill: "none", stroke: "#06f", "stroke-width": 2 });
  document.body.append(svg);
}

// ------------------------------------------------------------------ playing

const cases = new Map(); // key -> {size, a, b, when, count, first, shot}
const consoleErrors = [];
const slug = (text) => text.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "").slice(0, 90);
const primaryMoment = (sample) => {
  const motion = sample.anim.filter((a) => /moving|flight|collection/.test(a));
  return motion.length ? motion.join(" + ") : "table still";
};

let searching = Promise.resolve();
const searchTurn = () => {
  let release;
  const turn = new Promise((resolve) => (release = resolve));
  const ready = searching;
  searching = searching.then(() => turn);
  return ready.then(() => release);
};

async function recordCase(page, name, overlap, when, extra = {}) {
  const key = `${name} | ${overlap.a} x ${overlap.b} | ${when}`;
  const known = cases.get(key);
  if (known) {
    known.count++;
    return;
  }
  const record = {
    size: name,
    a: overlap.a,
    b: overlap.b,
    when,
    ...extra,
    aRect: overlap.aRect,
    count: 1,
    shot: join(OUT, `${name}__${slug(`${overlap.a} x ${overlap.b} ${when}`)}.png`),
  };
  cases.set(key, record);
  await page.evaluate(highlight, overlap);
  await page.screenshot({ path: record.shot });
  await page.evaluate(() => document.getElementById("__clearance-mark")?.remove());
  console.log(`  [${name}] ${overlap.a} x ${overlap.b} — ${when}`);
}

async function checkScreen(page, name, root, when) {
  await page.waitForTimeout(450); // let the screen's own entrance finish
  for (const overlap of await page.evaluate(screenCheck, { root, slack: SLACK })) {
    await recordCase(page, name, overlap, when, { phase: "screen" });
  }
}

async function playSize(size) {
  const name = sizeName(size);
  const phone = Math.min(size.width, size.height) <= 430;
  const context = await browser.newContext({
    viewport: size,
    ...(phone ? { hasTouch: true, isMobile: true, deviceScaleFactor: 3 } : {}),
  });
  const page = await context.newPage();
  page.on("console", (message) => {
    if (message.type() === "error") consoleErrors.push(`[${name}] ${message.text()}`);
  });
  page.on("pageerror", (error) => consoleErrors.push(`[${name}] ${error}`));
  await page.addInitScript(() => {
    try {
      localStorage.setItem("tv:music", "off");
      localStorage.setItem("tv:effects", "off");
    } catch {}
  });

  await page.goto(URL);
  await page.waitForSelector("#play-online", { state: "visible", timeout: 20000 });
  await page.fill("#player-name", "Clearance");
  await page.evaluate(() => document.activeElement?.blur());
  await checkScreen(page, name, "#start-screen", "start screen");
  await page.click("#friends-button");
  await checkScreen(page, name, "#start-screen", "friends step");
  await page.click("#friends-back");
  // Two pages searching at once would be seated together, so one size searches at a time, and gives up.
  const release = await searchTurn();
  try {
    await page.evaluate(() => document.getElementById("play-online").click());
    await page.waitForSelector("#search-panel:not(.hidden)", { timeout: 20000 });
    await page.waitForFunction(() => document.getElementById("search-seconds").textContent !== "", null, { timeout: 15000 }).catch(() => {});
    await checkScreen(page, name, "#search-panel", "search screen");
    await page.click("#search-cancel");
    await page.waitForSelector("#start-screen:not(.hidden)", { timeout: 15000 });
  } finally {
    release();
  }
  // Each size plays its own table: a Quick match with three bots.
  await page.click("#friends-button");
  await page.click('#mode-cards [data-target="2"]');
  await page.click("#create-button");
  await page.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 20000 });
  await checkScreen(page, name, "#lobby-panel", "lobby");
  for (let bot = 0; bot < 3; bot++) {
    await page.evaluate(() => window.__game.addBot());
    await page.waitForFunction((count) => (window.__game.state().members?.length ?? 0) >= count, bot + 2, { timeout: 15000 }).catch(() => {});
  }
  await page.waitForFunction(() => !document.getElementById("start-game").disabled, null, { timeout: 15000 });
  await page.click("#start-game");
  const momentsShot = new Set();
  let menuChecked = false;
  let resultChecked = false;

  let samples = 0;
  let pendingSince = 0;
  let pendingKey = "";
  let resultSince = 0;
  let emotedFor = -1;
  let handsDone = 0;
  let lastResultKey = "";
  const started = Date.now();
  const deadline = started + 140_000 * HANDS + 60_000;

  while (Date.now() < deadline) {
    const tick = Date.now();
    let sample;
    try {
      sample = await page.evaluate(measure, SLACK);
    } catch (error) {
      consoleErrors.push(`[${name}] measure failed: ${error}`);
      break;
    }
    samples++;

    if (process.env.MOMENTS) {
      const kinds = [
        sample.anim.includes("hand moving") && sample.phase === "bidding" && "deal",
        sample.anim.includes("card flight") && "card-flight",
        sample.anim.some((a) => a.startsWith("outcome")) && "trick-outcome",
        sample.anim.includes("trick collection") && "trick-collection",
        sample.anim.some((a) => a.startsWith("moment")) && "table-moment",
        sample.anim.includes("emote bubble") && "emote",
        sample.pending?.kind === "bid" && "bid-prompt",
        sample.pending?.kind === "trump" && "trump-prompt",
        sample.anim.includes("result panel") && "result",
        sample.status && sample.anim.length === 0 && "status-line",
      ].filter(Boolean);
      for (const kind of kinds) {
        if (momentsShot.has(kind)) continue;
        momentsShot.add(kind);
        await page.screenshot({ path: join(OUT, `${name}__moment-${kind}.png`) });
      }
    }
    for (const overlap of sample.overlaps) {
      await recordCase(page, name, overlap, primaryMoment(sample), {
        phase: sample.phase,
        pending: sample.pending?.kind ?? null,
        anim: sample.anim,
        status: sample.status,
        cardMoving: overlap.cardMoving ?? null,
      });
    }
    // the menu, once, over a hand in play
    if (!menuChecked && sample.phase === "playing" && sample.hand.length === 6) {
      menuChecked = true;
      await page.click("#menu-button");
      await checkScreen(page, name, "#menu-panel", "menu open");
      await page.click("#menu-button");
    }
    if (!resultChecked && sample.resultShown) {
      resultChecked = true;
      await checkScreen(page, name, "#result-panel", "result panel");
    }

    // --- drive the match like an unhurried player
    const request = sample.pending;
    const key = request ? `${request.kind}:${sample.hand.length}:${request.minBid ?? ""}` : "";
    if (key !== pendingKey) {
      pendingKey = key;
      pendingSince = Date.now();
    }
    if (request && Date.now() - pendingSince > (request.kind === "play" ? 900 : 1200)) {
      await page.evaluate((request) => {
        const game = window.__game;
        if (request.kind === "bid") {
          if (request.minBid === 16) game.bid(16);
          else game.pass();
        } else if (request.kind === "trump") {
          game.trump(game.state().hand[0].suit);
        } else if (request.kind === "play") {
          const legal = game.legalCards();
          if (legal.length) game.play(legal[0]);
        }
      }, request);
      pendingSince = Date.now() + 60_000; // once per request
    }
    // a reaction from our own seat, once per hand, mid-play
    if (sample.phase === "playing" && sample.trumpSet && sample.hand.length === 5 && emotedFor !== handsDone) {
      emotedFor = handsDone;
      await page.evaluate(() => window.__game.emote("wow"));
    }
    if (sample.resultShown) {
      const resultKey = `${sample.matchUs}:${sample.matchThem}`;
      if (resultKey !== lastResultKey) {
        lastResultKey = resultKey;
        resultSince = Date.now();
        handsDone++;
      }
      if (sample.goHomeShown || handsDone >= HANDS) {
        if (Date.now() - resultSince > 2500) break;
      } else if (sample.nextHandShown && Date.now() - resultSince > 2500) {
        await page.evaluate(() => window.__game.nextHand());
        resultSince = Date.now() + 60_000;
      }
    }

    const spent = Date.now() - tick;
    if (spent < SAMPLE_MS) await new Promise((resolve) => setTimeout(resolve, SAMPLE_MS - spent));
  }
  if (handsDone < HANDS && Date.now() >= deadline) consoleErrors.push(`[${name}] ran out of time after ${handsDone} hands`);
  console.log(`[${name}] ${handsDone} hand(s), ${samples} samples in ${Math.round((Date.now() - started) / 1000)}s`);
  await page.evaluate(() => window.__game.leaveMatch?.()).catch(() => {});
  await context.close();
}

const queue = [...SIZES];
await Promise.all(
  Array.from({ length: Math.min(PARALLEL, queue.length) }, async () => {
    for (let size = queue.shift(); size; size = queue.shift()) await playSize(size);
  })
);
await browser.close();

const all = [...cases.values()];
// The bid panel is being redesigned elsewhere: what it lands on is reported, apart, unless STRICT is set.
const deferred = process.env.STRICT ? [] : all.filter((record) => /bid panel/.test(`${record.a} ${record.b}`));
const found = all.filter((record) => !deferred.includes(record));
writeFileSync(join(OUT, "report.json"), JSON.stringify({ sizes: SIZES.map(sizeName), hands: HANDS, slack: SLACK, overlaps: found, deferred, consoleErrors }, null, 2));
if (deferred.length) {
  console.log(`\n${deferred.length} overlap(s) of the bid panel, not counted (STRICT=1 counts them):`);
  for (const record of deferred) console.log(`  ${record.size}  ${record.a} x ${record.b}  [${record.when}]  ${record.shot}`);
}
console.log(`\n${found.length} distinct overlap(s) across ${SIZES.length} sizes:`);
for (const record of found) {
  console.log(`  ${record.size}  ${record.a} x ${record.b}  [${record.when}; ${record.phase}${record.pending ? `, asked to ${record.pending}` : ""}]  x${record.count}`);
  console.log(`      ${record.shot}`);
}
if (consoleErrors.length) {
  console.log(`\nconsole errors:\n  ${consoleErrors.join("\n  ")}`);
}
process.exit(found.length || consoleErrors.length ? 1 : 0);
