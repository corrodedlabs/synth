// Bakes the link-preview images: public/og.jpg (any link to the site) and public/og-invite.jpg (an
// invite link, ?join=ROOM, swapped in by netlify/edge-functions/invite-preview.ts). Both are 1200×630,
// but WhatsApp often shows only a square thumbnail cut from the middle, so everything that matters sits
// in the central 630×630 and the sides only carry loose cards. Uses the web client's own card art and
// fonts, so rerun it when those change, with the dev server up:
//   npm run dev -- --port 5179
//   node scripts/bake-og.mjs http://localhost:5179/ public
// Keep each file well under 300 KB: WhatsApp drops large preview images.
import { readFileSync, statSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const [url = "http://localhost:5179/", outDir = "public"] = process.argv.slice(2);
// Fonts and the ring are inlined from public/, since the page is built with setContent and has no origin.
const publicDir = join(dirname(fileURLToPath(import.meta.url)), "..", "public");
const inline = (file, type) =>
  `data:${type};base64,${readFileSync(join(publicDir, file)).toString("base64")}`;
const regular = inline("fonts/cormorant-garamond.woff2", "font/woff2");
const italic = inline("fonts/cormorant-garamond-italic.woff2", "font/woff2");
const enso = inline("textures/enso.webp", "image/webp");

const VARIANTS = [
  {
    file: "og.jpg",
    line: "The card game, online. Free, no signup.",
    pill: "28.corrodedlabs.com",
  },
  {
    file: "og-invite.jpg",
    line: "You’re invited to a table",
    pill: "Tap to take your seat",
  },
];

const browser = await chromium.launch({
  headless: !process.env.HEADED,
  channel: process.env.CI ? undefined : "chrome",
});

// The card faces come from the client's texture code, as data URLs.
const source = await browser.newPage();
source.on("pageerror", (error) => {
  console.error(error);
  process.exitCode = 1;
});
await source.goto(url);
const cards = await source.evaluate(async () => {
  const { ZenCardTextures } = await import("/src/utils/ZenCardTextures.ts");
  const textures = new ZenCardTextures();
  await textures.waitForLoad();
  await document.fonts.ready;
  const toUrl = (image) => {
    const canvas = document.createElement("canvas");
    canvas.width = image.width;
    canvas.height = image.height;
    canvas.getContext("2d").drawImage(image, 0, 0);
    return canvas.toDataURL("image/png");
  };
  const face = (suit, rank) => toUrl(textures.getCardTexture(suit, rank).image);
  return {
    J: face("hearts", "J"),
    9: face("diamonds", "9"),
    A: face("clubs", "A"),
    10: face("spades", "10"),
    K: face("spades", "K"),
    Q: face("hearts", "Q"),
    8: face("clubs", "8"),
    7: face("diamonds", "7"),
    back: toUrl(textures.getBackTexture().image),
  };
});
await source.close();

const page = await browser.newPage({ viewport: { width: 1200, height: 630 } });
for (const variant of VARIANTS) {
  await page.setContent(html(variant));
  await page.evaluate(async () => {
    await document.fonts.ready;
    await Promise.all([...document.images].map((image) => image.decode()));
  });
  const path = join(outDir, variant.file);
  await page.screenshot({ path, type: "jpeg", quality: 86 });
  const kb = Math.round(statSync(path).size / 1024);
  console.log(`wrote ${path} (${kb} KB)`);
  if (kb > 300) {
    console.error(`${path} is over 300 KB; WhatsApp may drop it`);
    process.exitCode = 1;
  }
}
await browser.close();

function html({ line, pill }) {
  // [card, centre x, centre y, rotation, opacity]: the fan under the ring, then the loose cards at
  // the sides, which a square crop is free to cut.
  const fan = [
    ["J", 507, 296, -15],
    ["9", 569, 284, -5],
    ["A", 631, 284, 5],
    ["10", 693, 296, 15],
  ];
  const loose = [
    ["K", 125, 175, -14],
    ["back", 175, 470, 10],
    ["8", 1075, 170, 12],
    ["back", 1030, 470, -9],
  ];
  const card = ([name, x, y, rotation], extra = "") =>
    `<img class="card ${extra}" src="${cards[name]}" style="left:${x}px;top:${y}px;` +
    `transform:translate(-50%,-50%) rotate(${rotation}deg)">`;
  return `<!DOCTYPE html>
<html><head><meta charset="utf-8"><style>
  @font-face { font-family: "Cormorant Garamond"; font-weight: 300 700;
    src: url("${regular}") format("woff2"); }
  @font-face { font-family: "Cormorant Garamond"; font-style: italic; font-weight: 300 700;
    src: url("${italic}") format("woff2"); }
  * { margin: 0; box-sizing: border-box; }
  body { width: 1200px; height: 630px; overflow: hidden; position: relative; color: #1f1a17;
    font-family: "Cormorant Garamond", serif;
    background: radial-gradient(ellipse at 50% 40%, #fdfaf3 0%, #f7f1e7 55%, #efe5d8 100%); }
  .card { position: absolute; width: 104px; height: 154px; border-radius: 8px;
    box-shadow: 0 3px 10px rgba(59, 47, 42, 0.28); }
  .loose { width: 150px; height: 222px; opacity: 0.55; box-shadow: 0 2px 8px rgba(59, 47, 42, 0.18); }
  .ring { position: absolute; left: 600px; top: 140px; width: 262px; height: 262px;
    transform: translate(-50%, -50%) rotate(-8deg); mix-blend-mode: multiply; }
  .num { position: absolute; left: 600px; top: 132px; transform: translate(-50%, -50%);
    font-size: 128px; font-weight: 500; line-height: 1; font-variant-numeric: lining-nums; }
  .title { position: absolute; left: 0; right: 0; top: 384px; text-align: center;
    font-size: 76px; font-weight: 600; line-height: 1; letter-spacing: 0.5px; }
  .line { position: absolute; left: 0; right: 0; top: 466px; text-align: center;
    font-size: 34px; font-style: italic; font-weight: 500; color: #3b2f2a; }
  .pill { position: absolute; left: 600px; top: 528px; transform: translateX(-50%);
    padding: 10px 30px 13px; border-radius: 10px; background: #a33c2e; color: #fdfaf3;
    font-size: 32px; font-weight: 600; white-space: nowrap;
    box-shadow: 0 4px 0 #7c2c21, 0 6px 14px rgba(59, 47, 42, 0.25); }
</style></head><body>
  ${loose.map((c) => card(c, "loose")).join("\n  ")}
  <img class="ring" src="${enso}">
  <div class="num">28</div>
  ${fan.map((c) => card(c)).join("\n  ")}
  <div class="title">Twenty-Eight</div>
  <div class="line">${line}</div>
  <div class="pill">${pill}</div>
</body></html>`;
}
