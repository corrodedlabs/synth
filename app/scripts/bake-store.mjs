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

// Subtle Parchment Indian-craft theme (sunlit kora parchment + whisper-embossed lotus lattice
// + Malabar peacock-teal pills & bezels + temple vermilion accents), matching the Kalamkari logo.
const kalamkariIcon = inline(join(here, "..", "..", "android", "icon", "store", "play-icon-512.png"), "image/png");
const patSubtle =
  "data:image/svg+xml," +
  encodeURIComponent(
    `<svg xmlns="http://www.w3.org/2000/svg" width="112" height="112" viewBox="0 0 96 96">
      <g fill="none" stroke="#12464b" stroke-width="0.8" stroke-opacity="0.10">
        <path d="M48 16 C56 30 66 38 80 48 C66 58 56 66 48 80 C40 66 30 58 16 48 C30 38 40 30 48 16 Z"/>
        <circle cx="48" cy="48" r="7"/>
        <circle cx="48" cy="48" r="2" fill="#b23022" fill-opacity="0.20"/>
      </g>
    </svg>`
  );
const archSvg = (w = 560) =>
  `<svg class="arch-ornament" width="${w}" viewBox="0 0 260 30" fill="none" xmlns="http://www.w3.org/2000/svg">
    <path d="M8 26 C46 26 62 17 84 13 C103 9.5 117 13 130 3 C143 13 157 9.5 176 13 C198 17 214 26 252 26" stroke="#12464b" stroke-width="1.5" stroke-linecap="round" opacity="0.58"/>
    <circle cx="130" cy="3" r="2.3" fill="#b23224" opacity="0.78"/>
  </svg>`;

const parchmentBgCss = `
  background-color: #f0e3cc;
  background-image:
    url("${patSubtle}"),
    radial-gradient(circle at 50% 18%, #faf3e4 0%, #efe1c6 58%, #e1cca6 100%);`;

// --- Feature graphic (1024 × 500) in Subtle Parchment + Kalamkari Mandala ---
const renderFeatureGraphic = async () => {
  await render(
    1024,
    500,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1024px; height: 500px; position: relative; overflow: hidden; color: #123c40;
    font-family: "Cormorant Garamond", Georgia, serif; ${parchmentBgCss} }
  .frame { position: absolute; inset: 16px; border-radius: 14px; pointer-events: none;
    border: 1.5px solid rgba(18, 70, 75, 0.30);
    box-shadow: inset 0 0 0 5px rgba(201, 154, 72, 0.18); }
  .wrap { position: relative; z-index: 2; width: 100%; height: 100%;
    display: flex; align-items: center; justify-content: space-between; padding: 0 70px; }
  .left { width: 320px; display: flex; align-items: center; justify-content: center; }
  .icon { width: 300px; height: 300px; border-radius: 66px; object-fit: cover;
    box-shadow: 0 22px 46px rgba(34, 22, 12, 0.24), 0 0 0 2px rgba(201, 154, 72, 0.48); }
  .right { width: 550px; display: flex; flex-direction: column; align-items: flex-start; gap: 12px; }
  .pill { background: #12464b; color: #f8edd9; font-family: ${uiSans};
    font-size: 15px; font-weight: 700; letter-spacing: 2.6px;
    padding: 8px 20px; border-radius: 999px; }
  .title { font-size: 68px; font-weight: 700; line-height: 1.02; color: #123c40; letter-spacing: -0.5px; white-space: nowrap; }
  .sub { font-size: 30px; font-style: italic; font-weight: 600; color: #9c2b1e; }
  .chips { display: flex; gap: 10px; margin-top: 8px; }
  .chip { font-family: ${uiSans}; font-size: 16px; font-weight: 600; color: #123c40;
    padding: 8px 18px; border-radius: 999px;
    background: rgba(255, 252, 245, 0.74); border: 1.5px solid rgba(18, 70, 75, 0.26); }
</style></head><body>
  <div class="frame"></div>
  <div class="wrap">
    <div class="left"><img class="icon" src="${kalamkariIcon}"></div>
    <div class="right">
      <div class="pill">ZERO ADS · NO SIGNUP</div>
      <div class="title">28 · Twenty-Eight</div>
      <div class="sub">Hand-drawn cards · Authentic Thuruppu rules</div>
      <div class="chips">
        <span class="chip">Play Online</span>
        <span class="chip">WhatsApp Tables</span>
        <span class="chip">Smart Bots</span>
      </div>
    </div>
  </div>
</body></html>`,
    join(outDir, "feature-graphic-1024x500.png")
  );
};

if (iconsOnly) {
  await renderFeatureGraphic();
  await browser.close();
  process.exit();
}

// --- Tablet screenshots (16:9 landscape) in Subtle Parchment ---
if (tablet) {
  for (const [index, [file, badge, caption, line]] of SHOTS.entries()) {
    const shot = inline(join(shotsDir, file), "image/png");
    const html = `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1920px; height: 1080px; position: relative; overflow: hidden;
    ${parchmentBgCss} color: #123c40; font-family: ${fontStack}; }
  .frame { position: absolute; inset: 18px; border-radius: 22px; pointer-events: none;
    border: 1.5px solid rgba(18, 70, 75, 0.28);
    box-shadow: inset 0 0 0 6px rgba(201, 154, 72, 0.16); }
  .header { position: absolute; left: 0; right: 0; top: 32px; text-align: center; z-index: 2; }
  .badge { display: inline-block; padding: 7px 20px; border-radius: 999px; margin-bottom: 10px;
    background: #12464b; color: #f8edd9; font-family: ${uiSans}; font-size: 20px; font-weight: 700;
    letter-spacing: 1.8px; }
  .caption { font-size: ${lang === "en" ? 72 : 58}px; font-weight: 700; line-height: 1.05; color: #123c40; }
  .line { margin-top: 8px; font-family: ${uiSans}; font-size: 28px; font-weight: 600; color: #9c2b1e; }
  .tablet { position: absolute; left: 50%; top: 236px; width: 1410px; transform: translateX(-50%);
    padding: 14px; border-radius: 38px; background: #12464b;
    border: 2px solid rgba(201, 154, 72, 0.55);
    box-shadow: 0 28px 60px rgba(18, 59, 63, 0.26); z-index: 2; }
  .tablet img { display: block; width: 1378px; border-radius: 24px; }
</style></head><body>
  <div class="frame"></div>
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

// --- Phone Screenshots (1080 × 1920) in Subtle Parchment + Malabar Peacock-Teal ---
for (const [index, [file, badge, caption, line]] of SHOTS.entries()) {
  const shot = inline(join(shotsDir, file), "image/png");
  const titleSize = lang === "en" ? 94 : lang === "hi" ? 76 : 62;
  const subSize = lang === "en" ? 34 : lang === "hi" ? 30 : 27;
  await render(
    1080,
    1920,
    `<!DOCTYPE html><html><head><meta charset="utf-8"><style>${baseCss}
  body { width: 1080px; height: 1920px; position: relative; overflow: hidden;
    ${parchmentBgCss} color: #123c40; font-family: ${fontStack}; }
  .frame { position: absolute; inset: 22px; border-radius: 28px; pointer-events: none;
    border: 2px solid rgba(18, 70, 75, 0.28);
    box-shadow: inset 0 0 0 8px rgba(201, 154, 72, 0.17); }
  .header { position: absolute; left: 56px; right: 56px; top: 54px; text-align: center; z-index: 2;
    display: flex; flex-direction: column; align-items: center; }
  .arch-ornament { display: block; margin-bottom: 12px; }
  .badge { display: inline-block; padding: 10px 26px; border-radius: 999px; margin-bottom: 16px;
    background: #12464b; color: #f8edd9; font-family: ${uiSans}; font-size: 24px; font-weight: 700;
    letter-spacing: 2px; box-shadow: 0 6px 16px rgba(18, 59, 63, 0.22); }
  .caption { font-size: ${titleSize}px; font-weight: 700; line-height: 1.05; letter-spacing: -0.5px;
    color: #123c40; }
  .line { margin-top: 12px; font-family: ${uiSans}; font-size: ${subSize}px; font-weight: 600;
    color: #9c2b1e; line-height: 1.25; }
  .phone { position: absolute; left: 50%; top: 424px; width: 816px; transform: translateX(-50%);
    padding: 16px; border-radius: 66px; background: #12464b;
    border: 2.5px solid rgba(201, 154, 72, 0.55);
    box-shadow: 0 34px 72px rgba(18, 59, 63, 0.28), 0 8px 20px rgba(34, 22, 12, 0.16); z-index: 2; }
  .phone img { display: block; width: 779px; border-radius: 52px; }
</style></head><body>
  <div class="frame"></div>
  <div class="header">
    ${archSvg(620)}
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
  await renderFeatureGraphic();
}

await browser.close();
