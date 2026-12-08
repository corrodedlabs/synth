// Drives a full game of 28 against the server bots through the browser UI:
// Play online, then Play with bots now.
// Exercises real pointer gestures (drag + click-to-play) for the first two
// plays, then the debug bridge. Usage: node scripts/play-game.mjs [url]
// Screenshots land in /tmp/game-shots.
import { chromium } from "playwright";
import { existsSync, mkdirSync } from "node:fs";

const URL = process.argv[2] ?? "http://localhost:5173/";
const SHOTS = "/tmp/game-shots";
mkdirSync(SHOTS, { recursive: true });

// Prefer the sandbox chromium when present (Linux CI), else system Chrome.
// HEADED=1 opens a visible browser window.
const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium")
    ? { executablePath: "/usr/bin/chromium" }
    : { channel: "chrome" }),
  headless: !process.env.HEADED,
  // software GL for Linux CI; Chrome on macOS refuses it and has a real GPU
  args: process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"],
});
const page = await browser.newPage({ viewport: { width: 1280, height: 800 } });

const errors = [];
page.on("console", (msg) => {
  if (msg.type() === "error") errors.push(msg.text());
});
page.on("pageerror", (error) => errors.push(String(error)));

const shot = (name) => page.screenshot({ path: `${SHOTS}/${name}.png` });

// Played cards slide in from their seat, so measure them only once none is moving.
const settledPlayedCards = async () => {
  // Ask the game rather than compare positions: on a slow software GPU one frame can outlast the
  // sampling gap, so two equal samples don't prove a card has landed.
  await page
    .waitForFunction(() => window.__game.playedCardBounds().every((c) => !c.moving), null, { timeout: 6000 })
    .catch(() => {});
};

const getState = () =>
  page.evaluate(() => {
    const state = window.__game.state();
    return {
      phase: state.phase,
      pending: state.pendingRequest,
      hand: state.hand.map((card) => card.id),
      played: state.playedCards.length,
      tricks: state.tricks + state.theirTricks,
      statusText: document.getElementById("status-line")?.textContent ?? "",
      currentBid: state.currentBid,
      finalBid: state.finalBid,
      bidWinner: state.bidWinner,
      trumpSuit: state.trumpSuit,
      trumpExposed: state.trumpExposed,
      points: state.points,
      legal: window.__game.legalCards(),
      trickOutcome: {
        visible: document.getElementById("trick-outcome")?.classList.contains("visible") ?? false,
        text: document.getElementById("trick-outcome")?.textContent ?? "",
      },
    };
  });

console.log(`navigating to ${URL}`);
await page.goto(URL);
await page.waitForSelector("#play-online", { state: "visible", timeout: 15000 });
await shot("01-start");

// --- Play online: search, then stop waiting and fill the table with bots ---
await page.fill("#player-name", "Tester");
await page.click("#play-online");
await page.waitForSelector("#search-panel:not(.hidden)", { timeout: 15000 });
// the server's first status puts a clock on the table
await page.waitForFunction(
  () => document.getElementById("search-seconds").textContent !== "" ||
    window.__game.state().phase !== "searching",
  undefined,
  { timeout: 15000 }
);
await shot("01b-search");
if ((await page.evaluate(() => window.__game.state().phase)) === "searching") {
  await page.click("#search-bots-now");
}
await page.waitForFunction(() => window.__game.state().seatNames !== null, undefined, { timeout: 15000 });
if (!(await page.evaluate(() => document.getElementById("lobby-panel").classList.contains("hidden")))) {
  throw new Error("an online match showed the lobby");
}
if (!(await page.evaluate(() => document.getElementById("search-panel").classList.contains("hidden")))) {
  throw new Error("the search screen stayed up after the deal");
}

// three bots, three different faces and names
const tableBots = await page.evaluate(() => {
  const state = window.__game.state();
  return state.seatMembers
    .map((member, seat) => ({ member, name: state.seatNames[seat] }))
    .filter((seat) => /^bot-\d+$/.test(seat.member));
});
if (
  tableBots.length !== 3 ||
  new Set(tableBots.map((bot) => bot.name)).size !== 3 ||
  tableBots.some((bot) => /^Bot \d+$/.test(bot.name))
) {
  throw new Error(`bot personas are not distinct: ${JSON.stringify(tableBots)}`);
}
console.log(`online match with ${tableBots.map((bot) => bot.name).join(", ")}`);

let didBid = false;
let shotFullHand = false;
let shotTrick = false;
let shotTrickEnd = false;
let dimmingChecked = false;
let seatPresentationChecked = false;
let seatClearanceChecked = false;
let lastLog = "";
let playsMade = 0;
const gestureResults = [];
const deadline = Date.now() + 180_000;

const playByGesture = async (cardId, kind) => {
  const pos = await page.evaluate((id) => window.__game.cardScreenPos(id), cardId);
  if (!pos) return false;
  if (kind === "drag") {
    await page.mouse.move(pos.x, pos.y);
    await page.mouse.down();
    await page.mouse.move(pos.x, pos.y - 40, { steps: 4 });
    await page.mouse.move(640, 430, { steps: 12 });
    await page.mouse.up();
  } else {
    await page.mouse.click(pos.x, pos.y);
  }
  await page.waitForTimeout(400);
  const after = await getState();
  return !after.hand.includes(cardId);
};

while (Date.now() < deadline) {
  const state = await getState();

  if (!seatPresentationChecked && state.phase !== "lobby") {
    const seats = await page.evaluate(() =>
      [...document.querySelectorAll(".seat-name-label.visible")].map((seat) => {
        const marker = seat.querySelector(".seat-marker");
        const avatar = seat.querySelector(".player-avatar");
        if (!(marker instanceof HTMLElement) || !(avatar instanceof HTMLElement)) return null;
        const markerRect = marker.getBoundingClientRect();
        const avatarRect = avatar.getBoundingClientRect();
        const style = getComputedStyle(avatar);
        return {
          avatarSmaller:
            avatarRect.width < markerRect.width * 0.65 && avatarRect.height < markerRect.height * 0.65,
          avatarBorderless:
            style.borderTopWidth === "0px" && style.backgroundColor === "rgba(0, 0, 0, 0)",
        };
      })
    );
    if (
      seats.length !== 3 ||
      seats.some((seat) => !seat?.avatarSmaller || !seat.avatarBorderless)
    ) {
      errors.push(`desktop seat proportions are invalid: ${JSON.stringify(seats)}`);
    }
    seatPresentationChecked = true;
  }

  if (state.played >= 2 && !seatClearanceChecked) {
    await settledPlayedCards();
    const layout = await page.evaluate(() => ({
      markers: [...document.querySelectorAll(".seat-marker")].map((marker) => {
        const rect = marker.getBoundingClientRect();
        return { left: rect.left, top: rect.top, right: rect.right, bottom: rect.bottom };
      }),
      cards: window.__game.playedCardBounds(),
    }));
    // The trick was collected while we waited: measure a later one instead.
    if (layout.cards.length < 2) continue;
    const overlaps = layout.markers.some((marker) =>
      layout.cards.some((card) =>
        card.left < marker.right && card.right > marker.left &&
        card.top < marker.bottom && card.bottom > marker.top
      )
    );
    if (overlaps) errors.push(`played cards overlap desktop seats: ${JSON.stringify(layout)}`);
    else console.log("played cards stay clear of desktop seat circles");
    seatClearanceChecked = true;
  }

  const logLine = `phase=${state.phase} pending=${state.pending?.kind ?? "-"} hand=${state.hand.length} tricks=${state.tricks} trump=${state.trumpSuit ?? "?"}${state.trumpExposed ? "!" : ""}`;
  if (logLine !== lastLog) {
    console.log(logLine);
    lastLog = logLine;
  }

  if (state.hand.length === 8 && !shotFullHand) {
    await page.waitForTimeout(700); // let the deal animation settle
    await shot("04-hand-8cards");
    shotFullHand = true;
  }
  if (state.played >= 3 && !shotTrick) {
    await shot("05-trick");
    shotTrick = true;
  }
  if (state.trickOutcome.visible && !shotTrickEnd) {
    await shot("05b-trick-end");
    console.log(`trick outcome: "${state.trickOutcome.text}"`);
    shotTrickEnd = true;
  }

  // one full hand is this script's scope; the match gate (hand-finished)
  // is where it ends — test-match.mjs covers multi-hand play
  if (state.phase === "hand-finished") {
    await shot("07-result");
    console.log("HAND FINISHED", JSON.stringify({ points: state.points, finalBid: state.finalBid, bidWinner: state.bidWinner }));
    break;
  }

  if (state.pending?.kind === "bid") {
    if (!didBid) await shot("02-bid-panel");
    // whoever opens the auction must bid: there is no Pass to press
    const mustBid = await page.evaluate(() => document.getElementById("bid-pass").classList.contains("hidden"));
    if (mustBid || (!didBid && state.pending.currentBid < 20)) {
      console.log(`raising to ${state.pending.currentBid + 1}`);
      await page.click("#bid-raise");
      didBid = true;
    } else {
      console.log("passing");
      await page.click("#bid-pass");
    }
    await page.waitForTimeout(300);
    continue;
  }

  if (state.pending?.kind === "trump") {
    await shot("03-trump-panel");
    console.log("choosing trump: hearts");
    await page.click('#trump-panel [data-suit="hearts"]');
    await page.waitForTimeout(300);
    continue;
  }

  if (state.pending?.kind === "play") {
    // dimming must mirror legality exactly (checked once, mid-hand)
    if (!dimmingChecked && state.hand.length <= 6 && state.legal.length < state.hand.length) {
      const cardStates = await page.evaluate(() => window.__game.cardStates());
      const wrong = cardStates.filter((s) => s.dimmed === state.legal.includes(s.id));
      if (wrong.length) {
        console.log("DIMMING MISMATCH:", JSON.stringify(wrong));
        errors.push("dimming does not mirror legality");
      } else {
        console.log(`dimming mirrors legality (${state.legal.length}/${state.hand.length} playable)`);
      }
      dimmingChecked = true;
    }
    const exposable = await page.evaluate(() => {
      const button = document.getElementById("expose-button");
      return button && !button.classList.contains("hidden");
    });
    if (exposable && !state.trumpExposed) {
      console.log("exposing trump");
      await page.click("#expose-button");
      await page.waitForTimeout(300);
      continue;
    }
    const cardId = state.legal[0];
    if (cardId) {
      playsMade++;
      if (playsMade === 1) {
        const ok = await playByGesture(cardId, "drag");
        gestureResults.push(`drag: ${ok ? "ok" : "FAILED"}`);
        console.log(`played ${cardId} via drag → ${ok ? "ok" : "FAILED"}`);
        if (!ok) await page.evaluate((id) => window.__game.play(id), cardId);
      } else if (playsMade === 2) {
        const ok = await playByGesture(cardId, "click");
        gestureResults.push(`click: ${ok ? "ok" : "FAILED"}`);
        console.log(`played ${cardId} via click → ${ok ? "ok" : "FAILED"}`);
        if (!ok) await page.evaluate((id) => window.__game.play(id), cardId);
      } else {
        console.log(`playing ${cardId} (${playsMade}/8)`);
        const ok = await page.evaluate((id) => window.__game.play(id), cardId);
        if (!ok) console.log(`!! play of ${cardId} was rejected`);
      }
      if (playsMade === 5) await shot("06-mid-game");
    }
    await page.waitForTimeout(400);
    continue;
  }

  // Hover across the hand while waiting (mimics a real player mousing
  // around) — this is exactly when the second deal lands, so it regression-
  // tests hover vs. re-arrange conflicts.
  if (state.phase === "bidding" || state.phase === "choosing-trump") {
    const x = 400 + ((Date.now() / 40) % 500);
    await page.mouse.move(x, 700, { steps: 2 });
  }

  await page.waitForTimeout(300);
}

const finalState = await getState();
console.log("gesture results:", gestureResults.join(", ") || "none");
if (finalState.phase !== "hand-finished") {
  console.log("TIMED OUT — final state:", JSON.stringify(finalState));
  await shot("99-timeout");
}
if (!seatPresentationChecked || !seatClearanceChecked) {
  errors.push("desktop seat presentation checks did not run");
}
if (errors.length) {
  console.log("CONSOLE ERRORS:");
  for (const error of errors) console.log("  " + error);
}

await browser.close();
process.exit(finalState.phase === "hand-finished" && errors.length === 0 ? 0 : 1);
