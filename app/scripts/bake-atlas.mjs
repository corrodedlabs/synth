// Bakes the card art into one image for the Android app, using the web client's own texture code, so
// the painted J of spades and inked 9s come along. Rerun it when the art changes, with the dev server up:
//   npm run dev -- --port 5179
//   node scripts/bake-atlas.mjs http://localhost:5179/ ../native/assets/cards.png
// The inked card edges are drawn at random, so a full bake changes every card a little. To redraw some and
// leave the rest of the image as it is, name them: ONLY=spades-J,hearts-9
// The grid must match table_atlas_uv in native/src/table.c.
import { readFileSync, writeFileSync } from "node:fs";
import { chromium } from "playwright";

const [url = "http://localhost:5179/", out = "../native/assets/cards.png"] = process.argv.slice(2);
const browser = await chromium.launch({
  headless: !process.env.HEADED,
  channel: process.env.CI ? undefined : "chrome",
});
const page = await browser.newPage();
page.on("pageerror", (error) => {
  console.error(error);
  process.exitCode = 1;
});
await page.goto(url);

const only = process.env.ONLY?.split(",") ?? null;
const existing = only && `data:image/png;base64,${readFileSync(out).toString("base64")}`;
const dataUrl = await page.evaluate(async ([only, existing]) => {
  const { ZenCardTextures } = await import("/src/utils/ZenCardTextures.ts");
  const textures = new ZenCardTextures();
  await textures.waitForLoad();
  await document.fonts.ready;

  const SUITS = ["hearts", "diamonds", "clubs", "spades"];
  const RANKS = ["J", "9", "A", "10", "K", "Q", "8", "7"];
  const CELL_W = 208;
  const CELL_H = 308;
  const GUTTER = 4;
  const canvas = document.createElement("canvas");
  canvas.width = CELL_W * 6;
  canvas.height = CELL_H * 6;
  const ctx = canvas.getContext("2d");
  ctx.imageSmoothingQuality = "high";
  if (existing) {
    const image = new Image();
    image.src = existing;
    await image.decode();
    ctx.drawImage(image, 0, 0);
  }

  const draw = (image, cell) => {
    const x = (cell % 6) * CELL_W;
    const y = Math.floor(cell / 6) * CELL_H;
    // Stretched through the gutter first, so a mip's bleed picks up the card and not its neighbour.
    ctx.drawImage(image, x, y, CELL_W, CELL_H);
    ctx.drawImage(image, x + GUTTER, y + GUTTER, CELL_W - GUTTER * 2, CELL_H - GUTTER * 2);
  };
  // The table draws the back small and flat, so it gets a printed frame on top of the web's ring: an ink
  // line, a red one inside it, and a suit in each corner. Without it a pile reads as a sheet of paper.
  const frameBack = (cell) => {
    const x = (cell % 6) * CELL_W + GUTTER;
    const y = Math.floor(cell / 6) * CELL_H + GUTTER;
    const w = CELL_W - GUTTER * 2;
    const h = CELL_H - GUTTER * 2;
    const line = (inset, width, colour, radius) => {
      ctx.beginPath();
      ctx.roundRect(x + inset, y + inset, w - inset * 2, h - inset * 2, radius);
      ctx.lineWidth = width;
      ctx.strokeStyle = colour;
      ctx.stroke();
    };
    line(11, 3, "rgba(28, 24, 20, 0.82)", 12);
    line(18, 1.6, "rgba(139, 38, 28, 0.85)", 8);
    ctx.font = "22px serif";
    ctx.textAlign = "center";
    ctx.textBaseline = "middle";
    const corners = [
      ["♠", 34, 36, "#1c1814"],
      ["♥", w - 34, 36, "#8b261c"],
      ["♦", 34, h - 36, "#8b261c"],
      ["♣", w - 34, h - 36, "#1c1814"],
    ];
    for (const [glyph, cx, cy, colour] of corners) {
      ctx.fillStyle = colour;
      ctx.fillText(glyph, x + cx, y + cy);
    }
  };
  SUITS.forEach((suit, s) =>
    RANKS.forEach((rank, r) => {
      if (!only || only.includes(`${suit}-${rank}`)) draw(textures.getCardTexture(suit, rank).image, s * 8 + r);
    })
  );
  if (!only) {
    draw(textures.getBackTexture().image, 32);
    frameBack(32);
  }
  return canvas.toDataURL("image/png");
}, [only, existing]);

writeFileSync(out, Buffer.from(dataUrl.split(",")[1], "base64"));
console.log(`wrote ${out}`);
await browser.close();
