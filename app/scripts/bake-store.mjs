// Bakes the Google Play listing art into android/icon/store/:
//   - five high-contrast phone screenshots (screenshot-1.png … screenshot-5.png, 1080 × 1920)
//   - localized Hindi/Malayalam phone screenshots into hi-IN/ and ml-IN/ with --lang=hi or --lang=ml
//   - the feature graphic (feature-graphic-1024x500.png, 1024 × 500)
//   - two card-forward 512 × 512 Play Store icon variants for Store Listing Experiments:
//       play-icon-variant-ink.png and play-icon-variant-crimson.png
//   - with --tablet, landscape 16:9 tablet screenshots: tablet-7in-1..5.png (1920 × 1080) and
//     tablet-10in-1..5.png (2560 × 1440).
//   - with --icons-only, bakes only the icon variants and feature graphic (no screenshots folder needed).
//
// With the dev server up (`cd app && npm run dev -- --port 5179`):
//   node scripts/bake-store.mjs <folder of app screenshots> [out folder] [http://localhost:5179/]
//   node scripts/bake-store.mjs --lang=hi <folder> [out folder] [http://localhost:5179/]
//   node scripts/bake-store.mjs --lang=ml <folder> [out folder] [http://localhost:5179/]
//   node scripts/bake-store.mjs --icons-only [out folder] [http://localhost:5179/]
//   node scripts/bake-store.mjs --tablet <folder of tablet screenshots> [out folder] [http://localhost:5179/]
// Play wants PNG or JPEG without transparency, so every page here paints an opaque background.
import { mkdirSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const here = dirname(fileURLToPath(import.meta.url));
const rawArgs = process.argv.slice(2);
let tablet = false;
let iconsOnly = false;
let lang = "en";
const args = [];
for (const a of rawArgs) {
  if (a === "--tablet") tablet = true;
  else if (a === "--icons-only") iconsOnly = true;
  else if (a.startsWith("--lang=")) lang = a.slice("--lang=".length);
  else args.push(a);
}

const defaultOut = join(here, "..", "..", "android", "icon", "store");
let shotsDir;
let outDir;
let url;
if (iconsOnly) {
  [outDir = defaultOut, url = "http://localhost:5179/"] = args;
} else {
  [shotsDir, outDir = defaultOut, url = "http://localhost:5179/"] = args;
  if (!shotsDir) {
    console.error("usage: node scripts/bake-store.mjs [--lang=en|hi|ml] [--tablet] <screenshots dir> [out dir] [dev server url]");
    console.error("   or: node scripts/bake-store.mjs --icons-only [out dir] [dev server url]");
    process.exit(2);
  }
}

// [screenshot file, badge (optional), headline, subline], in high-conversion listing order.
const COPY = {
  en: [
    ["trick.png", "NO ADS · NO SIGNUP", "Play 28 Online", "Full 8-card tricks · Real rules · Free"],
    ["lobby.png", "WHATSAPP INVITE", "Play With Friends", "Share a table link · Bots fill empty seats"],
    ["bid.png", "CLASSIC AUCTION", "Bid 16 to 28", "Partner opposite you · Make your bid to score"],
    ["trump.png", "HIDDEN THURUPPU", "Hide the Trump", "Pick in secret · Reveal only when asked"],
    ["start.png", "HAND-DRAWN CARDS", "Instant 28 Tables", "Play online, with friends or smart bots"],
  ],
  hi: [
    ["trick.png", "बिना विज्ञापन · मुफ़्त", "28 ऑनलाइन खेलें", "असली नियम · बिना साइन-अप · तुरंत शुरू"],
    ["lobby.png", "WHATSAPP लिंक", "दोस्तों के साथ खेलें", "टेबल लिंक भेजें · खाली सीट पर बॉट्स"],
    ["bid.png", "असली बोली", "16 से 28 तक बोली", "पार्टनर के साथ खेलें · बोली जीतें"],
    ["trump.png", "छुपा हुआ ट्रम्प", "ट्रम्प छुपाकर चुनें", "माँगे जाने पर ही खुलेगा ट्रम्प"],
    ["start.png", "हाथ से बने पत्ते", "तुरंत टेबल शुरू", "ऑनलाइन, दोस्तों या स्मार्ट बॉट्स के साथ"],
  ],
  ml: [
    ["trick.png", "പരസ്യങ്ങളില്ല · സൗജന്യം", "28 ഓൺലൈൻ കളിക്കൂ", "യഥാർത്ഥ നിയമങ്ങൾ · സൈൻ-അപ്പ് വേണ്ട"],
    ["lobby.png", "WHATSAPP ലിങ്ക്", "കൂട്ടുകാരോടൊപ്പം", "ലിങ്ക് അയക്കൂ · ഒഴിഞ്ഞ സീറ്റിൽ ബോട്ടുകൾ"],
    ["bid.png", "ലേലം വിളി", "16 മുതൽ 28 വരെ", "പങ്കാളിയോടൊപ്പം ലേലം നേടി ജയിക്കൂ"],
    ["trump.png", "രഹസ്യ തുറുപ്പ്", "തുറുപ്പ് ഒളിപ്പിക്കൂ", "ആവശ്യപ്പെടുമ്പോൾ മാത്രം തുറക്കും"],
    ["start.png", "കൈകൊണ്ട് വരച്ച ചീട്ട്", "നിമിഷങ്ങൾക്കകം കളി", "ഓൺലൈൻ, കൂട്ടുകാർ അല്ലെങ്കിൽ ബോട്ടുകൾ"],
  ],
};

const SHOTS = COPY[lang];
if (!SHOTS) {
  console.error(`unknown --lang=${lang} (expected en, hi, or ml)`);
  process.exit(2);
}

const langFolder = lang === "en" ? outDir : join(outDir, lang === "hi" ? "hi-IN" : "ml-IN");
mkdirSync(langFolder, { recursive: true });
mkdirSync(outDir, { recursive: true });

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
    JH: face("hearts", "J"),
    "9S": face("spades", "9"),
    "9D": face("diamonds", "9"),
    AC: face("clubs", "A"),
    "10S": face("spades", "10"),
    back: toUrl(textures.getBackTexture().image),
  };
});
await source.close();

const fontStack =
  lang === "hi"
    ? `"Kohinoor Devanagari", "Noto Sans Devanagari", "Cormorant Garamond", serif`
    : lang === "ml"
      ? `"Malayalam Sangam MN", "Noto Sans Malayalam", "Cormorant Garamond", serif`
      : `"Cormorant Garamond", Georgia, serif`;

const uiSans =
  lang === "hi"
    ? `"Kohinoor Devanagari", "Noto Sans Devanagari", system-ui, sans-serif`
    : lang === "ml"
      ? `"Malayalam Sangam MN", "Noto Sans Malayalam", system-ui, sans-serif`
      : `-apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif`;

const baseCss = `
  @font-face { font-family: "Cormorant Garamond"; font-weight: 300 700; src: url("${regular}") format("woff2"); }
  @font-face { font-family: "Cormorant Garamond"; font-style: italic; font-weight: 300 700;
    src: url("${italic}") format("woff2"); }
  * { margin: 0; box-sizing: border-box; }`;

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

// --- Card-forward 512 × 512 Play Store icon variants (for Store Listing Experiments) ---
const renderIconVariants = async () => {
  // Variant A: Deep Sumi-Ink backdrop with fanned J♥ and 9♠ brush-ink cards + bold "28" crimson seal
  await render(
    512,
    512,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 512px; height: 512px; position: relative; overflow: hidden;
    background: radial-gradient(circle at 50% 34%, #352924 0%, #231b18 58%, #16110f 100%);
    font-family: "Cormorant Garamond", serif; }
  .card { position: absolute; width: 212px; height: 314px; border-radius: 20px;
    box-shadow: 0 18px 34px rgba(0, 0, 0, 0.55), 0 0 0 3px rgba(253, 250, 243, 0.85); }
  .left-card { left: 168px; top: 196px; transform: translate(-50%, -50%) rotate(-15deg); }
  .right-card { left: 344px; top: 196px; transform: translate(-50%, -50%) rotate(15deg); }
  .badge { position: absolute; left: 50%; top: 356px; transform: translate(-50%, -50%);
    width: 266px; height: 158px; border-radius: 36px;
    background: linear-gradient(180deg, #b84232 0%, #922e22 100%);
    border: 5px solid #fdfaf3;
    box-shadow: 0 14px 28px rgba(0, 0, 0, 0.55);
    display: flex; align-items: center; justify-content: center; }
  .num { color: #fdfaf3; font-size: 136px; font-weight: 700; line-height: 1;
    letter-spacing: -2px; font-variant-numeric: lining-nums;
    text-shadow: 0 4px 10px rgba(0, 0, 0, 0.35); margin-top: -6px; }
</style></head><body>
  <img class="card left-card" src="${cards.JH}">
  <img class="card right-card" src="${cards["9S"]}">
  <div class="badge"><span class="num">28</span></div>
</body></html>`,
    join(outDir, "play-icon-variant-ink.png")
  );

  // Variant B: Warm Vermilion seal backdrop with fanned J♥ and 9♠ cards + ivory "28" circle seal
  await render(
    512,
    512,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 512px; height: 512px; position: relative; overflow: hidden;
    background: radial-gradient(circle at 50% 30%, #b94434 0%, #9b3325 60%, #782318 100%);
    font-family: "Cormorant Garamond", serif; }
  .card { position: absolute; width: 214px; height: 316px; border-radius: 20px;
    box-shadow: 0 18px 34px rgba(45, 12, 8, 0.5), 0 0 0 3px #fdfaf3; }
  .left-card { left: 168px; top: 196px; transform: translate(-50%, -50%) rotate(-15deg); }
  .right-card { left: 344px; top: 196px; transform: translate(-50%, -50%) rotate(15deg); }
  .seal { position: absolute; left: 50%; top: 354px; transform: translate(-50%, -50%);
    width: 264px; height: 156px; border-radius: 36px;
    background: #fdfaf3;
    border: 5px solid #2b211d;
    box-shadow: 0 14px 28px rgba(45, 12, 8, 0.45);
    display: flex; align-items: center; justify-content: center; }
  .num { color: #1f1916; font-size: 138px; font-weight: 700; line-height: 1;
    letter-spacing: -2px; font-variant-numeric: lining-nums; margin-top: -6px; }
</style></head><body>
  <img class="card left-card" src="${cards.JH}">
  <img class="card right-card" src="${cards["9S"]}">
  <div class="seal"><span class="num">28</span></div>
</body></html>`,
    join(outDir, "play-icon-variant-crimson.png")
  );
};

// --- Feature graphic (1024 × 500) ---
const renderFeatureGraphic = async () => {
  const fan = [
    ["JH", 170, 300, -18],
    ["9D", 232, 286, -6],
    ["AC", 294, 286, 6],
    ["10S", 356, 300, 18],
  ];
  const cardHtml = ([name, x, y, rotation]) =>
    `<img class="card" src="${cards[name]}" style="left:${x}px;top:${y}px;transform:translate(-50%,-50%) rotate(${rotation}deg)">`;
  await render(
    1024,
    500,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1024px; height: 500px; position: relative; overflow: hidden; color: #1f1a17;
    font-family: "Cormorant Garamond", serif;
    background: radial-gradient(ellipse at 50% 30%, #fdfaf3 0%, #f7f1e7 55%, #efe5d8 100%); }
  .ring { position: absolute; left: 263px; top: 152px; width: 250px; height: 250px;
    transform: translate(-50%, -50%) rotate(-8deg); mix-blend-mode: multiply; }
  .num { position: absolute; left: 263px; top: 146px; transform: translate(-50%, -50%);
    font-size: 116px; font-weight: 600; line-height: 1; font-variant-numeric: lining-nums; }
  .card { position: absolute; width: 104px; height: 154px; border-radius: 8px;
    box-shadow: 0 3px 10px rgba(59, 47, 42, 0.28); }
  .back { position: absolute; width: 96px; height: 142px; border-radius: 8px; opacity: 0.45;
    box-shadow: 0 2px 8px rgba(59, 47, 42, 0.18); }
  .title { position: absolute; left: 500px; top: 104px; font-size: 92px; font-weight: 700; line-height: 1; }
  .line { position: absolute; left: 503px; top: 214px; font-size: 35px; font-style: italic; font-weight: 600;
    color: #3b2f2a; }
  .pill { position: absolute; left: 503px; top: 292px; padding: 11px 28px 14px; border-radius: 10px;
    background: #a33c2e; color: #fdfaf3; font-size: 32px; font-weight: 600; white-space: nowrap;
    box-shadow: 0 4px 0 #7c2c21, 0 6px 14px rgba(59, 47, 42, 0.25); }
  .free { position: absolute; left: 505px; top: 386px; font-size: 27px; font-weight: 600; color: #544741;
    letter-spacing: 0.4px; }
</style></head><body>
  <img class="back" src="${cards.back}" style="left:930px;top:-40px;transform:rotate(14deg)">
  <img class="back" src="${cards.back}" style="left:-36px;top:380px;transform:rotate(-10deg)">
  <img class="ring" src="${enso}">
  <div class="num">28</div>
  ${fan.map(cardHtml).join("\n  ")}
  <div class="title">Twenty-Eight</div>
  <div class="line">Bid, hide the trump, take the tricks</div>
  <div class="pill">Play online, with friends or bots</div>
  <div class="free">Free · No ads · No signup</div>
</body></html>`,
    join(outDir, "feature-graphic-1024x500.png")
  );
};

if (iconsOnly) {
  await renderIconVariants();
  await renderFeatureGraphic();
  await browser.close();
  process.exit();
}

// --- Tablet screenshots (16:9 landscape) ---
if (tablet) {
  for (const [index, [file, badge, caption, line]] of SHOTS.entries()) {
    const shot = inline(join(shotsDir, file), "image/png");
    const html = `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1920px; height: 1080px; position: relative; overflow: hidden;
    background: radial-gradient(ellipse at 50% 15%, #312722 0%, #1f1916 65%, #16110f 100%);
    color: #fdfaf3; font-family: ${fontStack}; }
  .header { position: absolute; left: 0; right: 0; top: 34px; text-align: center; }
  .badge { display: inline-block; padding: 6px 18px; border-radius: 999px; margin-bottom: 10px;
    background: #a33c2e; color: #fdfaf3; font-family: ${uiSans}; font-size: 20px; font-weight: 700;
    letter-spacing: 1.5px; }
  .caption { font-size: ${lang === "en" ? 72 : 58}px; font-weight: 700; line-height: 1.05; }
  .line { margin-top: 8px; font-family: ${uiSans}; font-size: 28px; font-weight: 500; color: #dfd1be; }
  .tablet { position: absolute; left: 50%; top: 234px; width: 1410px; transform: translateX(-50%);
    padding: 16px; border-radius: 38px; background: #100c0b;
    border: 2px solid rgba(253, 250, 243, 0.14);
    box-shadow: 0 28px 60px rgba(0, 0, 0, 0.55); }
  .tablet img { display: block; width: 1374px; border-radius: 24px; }
</style></head><body>
  <div class="header">
    <div class="badge">${badge}</div>
    <div class="caption">${caption}</div>
    <div class="line">${line}</div>
  </div>
  <div class="tablet"><img src="${shot}"></div>
</body></html>`;
    await render(1920, 1080, html, join(langFolder, `tablet-7in-${index + 1}.png`));
    await render(1920, 1080, html, join(langFolder, `tablet-10in-${index + 1}.png`), 4 / 3);
  }
  await browser.close();
  process.exit();
}

// --- High-contrast Phone Screenshots (1080 × 1920) ---
// Rich sumi-ink backdrop with crisp ivory headlines + vermilion pill badge so the warm-paper
// app UI pops cleanly even at tiny Play Store search-result thumbnail sizes.
for (const [index, [file, badge, caption, line]] of SHOTS.entries()) {
  const shot = inline(join(shotsDir, file), "image/png");
  const titleSize = lang === "en" ? 94 : lang === "hi" ? 76 : 64;
  const subSize = lang === "en" ? 36 : lang === "hi" ? 32 : 28;
  await render(
    1080,
    1920,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1080px; height: 1920px; position: relative; overflow: hidden;
    background: radial-gradient(ellipse at 50% 18%, #322823 0%, #201916 58%, #15100e 100%);
    color: #fdfaf3; font-family: ${fontStack}; }
  .glow { position: absolute; left: 50%; top: 960px; width: 920px; height: 920px;
    transform: translate(-50%, -50%); border-radius: 50%;
    background: radial-gradient(circle, rgba(163, 60, 46, 0.18) 0%, rgba(163, 60, 46, 0) 70%); }
  .header { position: absolute; left: 52px; right: 52px; top: 68px; text-align: center; }
  .badge { display: inline-block; padding: 10px 24px; border-radius: 999px; margin-bottom: 18px;
    background: #a33c2e; color: #fdfaf3; font-family: ${uiSans}; font-size: 24px; font-weight: 700;
    letter-spacing: 1.8px; box-shadow: 0 4px 14px rgba(0, 0, 0, 0.35); }
  .caption { font-size: ${titleSize}px; font-weight: 700; line-height: 1.06; letter-spacing: -0.5px;
    color: #fdfaf3; text-shadow: 0 3px 12px rgba(0, 0, 0, 0.4); }
  .line { margin-top: 14px; font-family: ${uiSans}; font-size: ${subSize}px; font-weight: 500;
    color: #e4d6c4; line-height: 1.25; }
  .phone { position: absolute; left: 50%; top: 382px; width: 792px; transform: translateX(-50%);
    padding: 15px; border-radius: 66px; background: #100c0b;
    border: 2px solid rgba(253, 250, 243, 0.16);
    box-shadow: 0 34px 72px rgba(0, 0, 0, 0.65), 0 8px 20px rgba(0, 0, 0, 0.45); }
  .phone img { display: block; width: 758px; border-radius: 52px; }
</style></head><body>
  <div class="glow"></div>
  <div class="header">
    <div class="badge">${badge}</div>
    <div class="caption">${caption}</div>
    <div class="line">${line}</div>
  </div>
  <div class="phone"><img src="${shot}"></div>
</body></html>`,
    join(langFolder, `screenshot-${index + 1}.png`)
  );
}

if (lang === "en") {
  await renderIconVariants();
  await renderFeatureGraphic();
}

await browser.close();
