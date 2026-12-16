// Bakes the link-preview images: public/og.jpg (any link to the site) and public/og-invite.jpg (an
// invite link, ?join=ROOM, swapped in by netlify/edge-functions/invite-preview.ts). Both are 1200×630,
// and everything important sits inside the central 630×630 square for WhatsApp square-cropped previews.
// Run from app/:
//   node scripts/bake-og.mjs
// Keep each file well under 300 KB: WhatsApp drops large preview images.
import { readFileSync, statSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const here = dirname(fileURLToPath(import.meta.url));
const publicDir = join(here, "..", "public");
const outDir = process.argv[2] && !process.argv[2].startsWith("http") ? process.argv[2] : publicDir;

const inline = (file, type) => `data:${type};base64,${readFileSync(file).toString("base64")}`;
const regular = inline(join(publicDir, "fonts/cormorant-garamond.woff2"), "font/woff2");
const italic = inline(join(publicDir, "fonts/cormorant-garamond-italic.woff2"), "font/woff2");
const kalamkariIcon = inline(join(here, "..", "..", "android", "icon", "store", "play-icon-512.png"), "image/png");

const patSubtle =
  "data:image/svg+xml," +
  encodeURIComponent(
    `<svg xmlns="http://www.w3.org/2000/svg" width="108" height="108" viewBox="0 0 96 96">
      <g fill="none" stroke="#12464b" stroke-width="0.8" stroke-opacity="0.10">
        <path d="M48 16 C56 30 66 38 80 48 C66 58 56 66 48 80 C40 66 30 58 16 48 C30 38 40 30 48 16 Z"/>
        <circle cx="48" cy="48" r="7"/>
        <circle cx="48" cy="48" r="2" fill="#b23022" fill-opacity="0.20"/>
      </g>
    </svg>`
  );

const archSvg = `<svg width="360" viewBox="0 0 260 28" fill="none" xmlns="http://www.w3.org/2000/svg">
  <path d="M8 24 C46 24 62 15 84 11 C103 8 117 11 130 2 C143 11 157 8 176 11 C198 15 214 24 252 24" stroke="#12464b" stroke-width="1.6" stroke-linecap="round" opacity="0.55"/>
  <circle cx="130" cy="2.5" r="2.5" fill="#b23224" opacity="0.8"/>
</svg>`;

const VARIANTS = [
  {
    file: "og.jpg",
    line: "The card game, online · Free, no ads, no signup",
    pill: "28.corrodedlabs.com",
  },
  {
    file: "og-invite.jpg",
    line: "You’re invited to a 28 table",
    pill: "Tap to take your seat",
  },
];

const browser = await chromium.launch({
  headless: !process.env.HEADED,
  channel: process.env.CI ? undefined : "chrome",
});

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
  return `<!DOCTYPE html>
<html><head><meta charset="utf-8"><style>
  @font-face { font-family: "Cormorant Garamond"; font-weight: 300 700;
    src: url("${regular}") format("woff2"); }
  @font-face { font-family: "Cormorant Garamond"; font-style: italic; font-weight: 300 700;
    src: url("${italic}") format("woff2"); }
  * { margin: 0; box-sizing: border-box; }
  body {
    width: 1200px; height: 630px; overflow: hidden; position: relative;
    color: #123c40; font-family: "Cormorant Garamond", Georgia, serif;
    background-color: #f0e3cc;
    background-image:
      url("${patSubtle}"),
      radial-gradient(circle at 50% 34%, #faf3e4 0%, #efe1c6 58%, #e1cca6 100%);
    display: flex; flex-direction: column; align-items: center; justify-content: center;
    text-align: center;
  }
  .frame {
    position: absolute; inset: 18px; border-radius: 16px; pointer-events: none;
    border: 1.5px solid rgba(18, 70, 75, 0.28);
    box-shadow: inset 0 0 0 6px rgba(201, 154, 72, 0.16);
  }
  .center {
    position: relative; z-index: 2; width: 610px;
    display: flex; flex-direction: column; align-items: center;
  }
  .icon {
    width: 248px; height: 248px; border-radius: 54px; object-fit: cover;
    box-shadow: 0 18px 40px rgba(34, 22, 12, 0.24), 0 0 0 2px rgba(201, 154, 72, 0.48);
    margin: 6px 0 18px;
  }
  .title {
    font-size: 76px; font-weight: 700; line-height: 0.98; color: #123c40;
    letter-spacing: 0.3px;
  }
  .line {
    margin-top: 8px; font-size: 32px; font-style: italic; font-weight: 600;
    color: #9c2b1e;
  }
  .pill {
    margin-top: 22px; padding: 11px 34px 13px; border-radius: 999px;
    background: #12464b; color: #f8edd9;
    font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
    font-size: 24px; font-weight: 700; letter-spacing: 0.6px; white-space: nowrap;
    box-shadow: 0 10px 24px rgba(18, 59, 63, 0.24), 0 0 0 1.5px rgba(201, 154, 72, 0.45);
  }
</style></head><body>
  <div class="frame"></div>
  <div class="center">
    ${archSvg}
    <img class="icon" src="${kalamkariIcon}">
    <div class="title">Twenty-Eight</div>
    <div class="line">${line}</div>
    <div class="pill">${pill}</div>
  </div>
</body></html>`;
}
