// Bakes the Google Play listing art into android/icon/store/: five phone screenshots with a caption over
// each (screenshot-1.png … screenshot-5.png, 1080 × 1920) and the feature graphic (1024 × 500). With
// --tablet, the folder holds landscape screenshots from a 16:9 tablet instead (2560 × 1440, same names), and
// it bakes tablet-7in-1.png … (1920 × 1080) and tablet-10in-1.png … (2560 × 1440): Play takes only 16:9 or
// 9:16 there, at least 1080 px a side for 10-inch. The
// screenshots are real ones from the Android app (adb exec-out screencap -p), named as in SHOTS below;
// the card faces and fonts are the web client's own. With the dev server up:
//   npm run dev -- --port 5179
//   node scripts/bake-store.mjs <folder of app screenshots> [out folder] [http://localhost:5179/]
//   node scripts/bake-store.mjs --tablet <folder of tablet screenshots> [out folder] [http://localhost:5179/]
// Play wants PNG or JPEG without transparency, so every page here paints an opaque background.
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const here = dirname(fileURLToPath(import.meta.url));
const args = process.argv.slice(2);
const tablet = args[0] === "--tablet";
if (tablet) args.shift();
const [shotsDir, outDir = join(here, "..", "..", "android", "icon", "store"), url = "http://localhost:5179/"] = args;
if (!shotsDir) {
  console.error("usage: node scripts/bake-store.mjs <folder of app screenshots> [out folder] [dev server url]");
  process.exit(2);
}

// [screenshot file, caption, line under it], in listing order.
const SHOTS = [
  ["trick3.png", "Play 28 online", "With friends, new players or bots, any time"],
  ["search.png", "A full table in seconds", "Play online finds players, bots fill the rest"],
  ["bid.png", "Bid from 16 to 28", "Make it and score, fall short and you’re set"],
  ["trump.png", "Pick trump in secret", "It stays hidden until someone asks to see it"],
  ["made.png", "Make your bid", "Hand-drawn cards and the real rules, free"],
];

const publicDir = join(here, "..", "public");
const inline = (file, type) => `data:${type};base64,${readFileSync(file).toString("base64")}`;
const regular = inline(join(publicDir, "fonts/cormorant-garamond.woff2"), "font/woff2");
const italic = inline(join(publicDir, "fonts/cormorant-garamond-italic.woff2"), "font/woff2");
const enso = inline(join(publicDir, "textures/enso.webp"), "image/webp");

const browser = await chromium.launch({ headless: !process.env.HEADED, channel: process.env.CI ? undefined : "chrome" });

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
    back: toUrl(textures.getBackTexture().image),
  };
});
await source.close();

const fonts = `
  @font-face { font-family: "Cormorant Garamond"; font-weight: 300 700; src: url("${regular}") format("woff2"); }
  @font-face { font-family: "Cormorant Garamond"; font-style: italic; font-weight: 300 700;
    src: url("${italic}") format("woff2"); }
  * { margin: 0; box-sizing: border-box; }
  body { position: relative; overflow: hidden; color: #1f1a17; font-family: "Cormorant Garamond", serif;
    background: radial-gradient(ellipse at 50% 30%, #fdfaf3 0%, #f7f1e7 55%, #efe5d8 100%); }`;

const render = async (width, height, html, path, scale = 1) => {
  const page = await browser.newPage({ viewport: { width, height }, deviceScaleFactor: scale });
  await page.setContent(html);
  await page.evaluate(async () => {
    await document.fonts.ready;
    await Promise.all([...document.images].map((image) => image.decode()));
  });
  await page.screenshot({ path, omitBackground: false });
  await page.close();
  console.log(`wrote ${path}`);
};

// --- tablet screenshots: the caption across the top, the app on its side in a dark frame under it. Laid
// out at 1920 × 1080 and drawn at 4/3 for 10-inch, so both sizes are the same picture.
if (tablet) {
  for (const [index, [file, caption, line]] of SHOTS.entries()) {
    const shot = inline(join(shotsDir, file), "image/png");
    const html = `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${fonts}
  body { width: 1920px; height: 1080px; }
  .caption { position: absolute; left: 0; right: 0; top: 44px; text-align: center; white-space: nowrap;
    font-size: 76px; font-weight: 600; line-height: 1; letter-spacing: -0.5px; }
  .line { position: absolute; left: 0; right: 0; top: 136px; text-align: center;
    font-size: 36px; font-style: italic; font-weight: 500; color: #6f625b; }
  .tablet { position: absolute; left: 50%; top: 212px; width: 1440px; transform: translateX(-50%);
    padding: 16px; border-radius: 40px; background: #2b2320;
    box-shadow: 0 26px 52px rgba(59, 47, 42, 0.28), 0 6px 16px rgba(59, 47, 42, 0.22); }
  .tablet img { display: block; width: 1408px; border-radius: 26px; }
</style></head><body>
  <div class="caption">${caption}</div>
  <div class="line">${line}</div>
  <div class="tablet"><img src="${shot}"></div>
</body></html>`;
    await render(1920, 1080, html, join(outDir, `tablet-7in-${index + 1}.png`));
    await render(1920, 1080, html, join(outDir, `tablet-10in-${index + 1}.png`), 4 / 3);
  }
  await browser.close();
  process.exit();
}

// --- the phone screenshots: a caption, then the app in a plain dark frame
for (const [index, [file, caption, line]] of SHOTS.entries()) {
  const shot = inline(join(shotsDir, file), "image/png");
  await render(
    1080,
    1920,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${fonts}
  body { width: 1080px; height: 1920px; }
  .caption { position: absolute; left: 60px; right: 60px; top: 92px; text-align: center; white-space: nowrap;
    font-size: 92px; font-weight: 600; line-height: 1.02; letter-spacing: -0.5px; }
  .line { position: absolute; left: 60px; right: 60px; top: 208px; text-align: center;
    font-size: 44px; font-style: italic; font-weight: 500; color: #6f625b; }
  .phone { position: absolute; left: 50%; top: 318px; width: 772px; transform: translateX(-50%);
    padding: 14px; border-radius: 64px; background: #2b2320;
    box-shadow: 0 30px 60px rgba(59, 47, 42, 0.28), 0 6px 16px rgba(59, 47, 42, 0.22); }
  .phone img { display: block; width: 744px; border-radius: 52px; }
</style></head><body>
  <div class="caption">${caption}</div>
  <div class="line">${line}</div>
  <div class="phone"><img src="${shot}"></div>
</body></html>`,
    join(outDir, `screenshot-${index + 1}.png`)
  );
}

// --- the feature graphic: the ring and a fan of cards on the left, the name and what it is on the right
const fan = [
  ["J", 170, 300, -18],
  ["9", 232, 286, -6],
  ["A", 294, 286, 6],
  ["10", 356, 300, 18],
];
const card = ([name, x, y, rotation]) =>
  `<img class="card" src="${cards[name]}" style="left:${x}px;top:${y}px;transform:translate(-50%,-50%) rotate(${rotation}deg)">`;
await render(
  1024,
  500,
  `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${fonts}
  body { width: 1024px; height: 500px; }
  .ring { position: absolute; left: 263px; top: 152px; width: 250px; height: 250px;
    transform: translate(-50%, -50%) rotate(-8deg); mix-blend-mode: multiply; }
  .num { position: absolute; left: 263px; top: 146px; transform: translate(-50%, -50%);
    font-size: 116px; font-weight: 500; line-height: 1; font-variant-numeric: lining-nums; }
  .card { position: absolute; width: 104px; height: 154px; border-radius: 8px;
    box-shadow: 0 3px 10px rgba(59, 47, 42, 0.28); }
  .back { position: absolute; width: 96px; height: 142px; border-radius: 8px; opacity: 0.5;
    box-shadow: 0 2px 8px rgba(59, 47, 42, 0.18); }
  .title { position: absolute; left: 500px; top: 112px; font-size: 92px; font-weight: 600; line-height: 1; }
  .line { position: absolute; left: 503px; top: 222px; font-size: 34px; font-style: italic; font-weight: 500;
    color: #3b2f2a; }
  .pill { position: absolute; left: 503px; top: 300px; padding: 10px 28px 13px; border-radius: 10px;
    background: #a33c2e; color: #fdfaf3; font-size: 32px; font-weight: 600; white-space: nowrap;
    box-shadow: 0 4px 0 #7c2c21, 0 6px 14px rgba(59, 47, 42, 0.25); }
  .free { position: absolute; left: 505px; top: 392px; font-size: 26px; color: #6f625b; letter-spacing: 0.4px; }
</style></head><body>
  <img class="back" src="${cards.back}" style="left:930px;top:-40px;transform:rotate(14deg)">
  <img class="back" src="${cards.back}" style="left:-36px;top:380px;transform:rotate(-10deg)">
  <img class="ring" src="${enso}">
  <div class="num">28</div>
  ${fan.map(card).join("\n  ")}
  <div class="title">Twenty-Eight</div>
  <div class="line">Bid, hide the trump, take the tricks</div>
  <div class="pill">Play online, with friends or bots</div>
  <div class="free">Free · no signup</div>
</body></html>`,
  join(outDir, "feature-graphic-1024x500.png")
);

await browser.close();
