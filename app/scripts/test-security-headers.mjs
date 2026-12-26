// The site under its real names with the headers in netlify.toml: a hand is played, every page is opened, an
// error is reported, and the browser may complain about none of it. Then what the headers are there to stop.
// Nothing leaves this computer: every name resolves here, over TLS with a certificate made for the run.
//   VITE_SERVER_URL=wss://twenty-eight-game.fly.dev/test npm run build
//   HEADED=1 node scripts/test-security-headers.mjs 8082 4180    (game server's port; first of four ports to use)
import { execFileSync } from "node:child_process";
import { existsSync, mkdtempSync, readFileSync, readdirSync, rmSync, statSync } from "node:fs";
import https from "node:https";
import net from "node:net";
import { tmpdir } from "node:os";
import { extname, join } from "node:path";
import tls from "node:tls";
import { chromium } from "playwright";

const [gamePort = "8082", firstPort = "4180"] = process.argv.slice(2);
const [SITE_PORT, GAME_PORT, REPORTS_PORT, OTHER_PORT] = [0, 1, 2, 3].map((step) => Number(firstPort) + step);
const SITE = "https://28.corrodedlabs.com";
const GAME_HOST = "twenty-eight-game.fly.dev";
const DIST = new URL("../dist/", import.meta.url).pathname;

const toml = readFileSync(new URL("../../netlify.toml", import.meta.url), "utf8");
const block = /\[\[headers\]\]\s*for = "\/\*"\s*\[headers\.values\]\n((?: +\S.*\n)+)/.exec(toml)?.[1] ?? "";
const HEADERS = Object.fromEntries([...block.matchAll(/^ +([\w-]+) = "(.*)"$/gm)].map(([, name, value]) => [name, value]));

const keys = mkdtempSync(join(tmpdir(), "headers-test-"));
execFileSync("openssl", ["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "2", "-subj", "/CN=localhost",
  "-keyout", join(keys, "key"), "-out", join(keys, "cert")], { stdio: "ignore" });
const secure = { key: readFileSync(join(keys, "key")), cert: readFileSync(join(keys, "cert")) };
rmSync(keys, { recursive: true });

const TYPES = { ".html": "text/html; charset=utf-8", ".js": "text/javascript", ".css": "text/css", ".webp": "image/webp",
  ".png": "image/png", ".jpg": "image/jpeg", ".ico": "image/x-icon", ".woff2": "font/woff2", ".xml": "text/xml",
  ".webmanifest": "application/manifest+json", ".json": "application/json", ".txt": "text/plain" };
const site = https.createServer(secure, (request, response) => {
  let file = join(DIST, decodeURIComponent(new URL(request.url, SITE).pathname));
  if (existsSync(file) && statSync(file).isDirectory()) file = join(file, "index.html");
  const found = existsSync(file);
  response.writeHead(found ? 200 : 404, { ...HEADERS, "Content-Type": TYPES[extname(file)] ?? "application/octet-stream" });
  response.end(found ? readFileSync(file) : "");
}).listen(SITE_PORT);
const game = tls.createServer(secure, (client) => {
  const server = net.connect(Number(gamePort), "localhost");
  client.on("error", () => server.destroy());
  server.on("error", () => client.destroy());
  client.pipe(server).pipe(client);
}).listen(GAME_PORT);
let reports = 0;
const reporter = https.createServer(secure, (request, response) => {
  request.on("data", () => {}).on("end", () => {
    if (request.method === "POST") reports++;
    response.writeHead(200, { "Access-Control-Allow-Origin": "*", "Access-Control-Allow-Headers": "*" });
    response.end("{}");
  });
}).listen(REPORTS_PORT);
const other = https.createServer(secure, (request, response) => {
  response.writeHead(200, { "Content-Type": "text/html" });
  response.end(`<iframe src="${SITE}/"></iframe>`);
}).listen(OTHER_PORT);

const browser = await chromium.launch({
  ...(existsSync("/usr/bin/chromium") ? { executablePath: "/usr/bin/chromium" } : { channel: "chrome" }),
  headless: !process.env.HEADED,
  args: [
    ...(process.platform === "darwin" ? [] : ["--enable-unsafe-swiftshader", "--use-angle=swiftshader"]),
    `--host-resolver-rules=MAP 28.corrodedlabs.com 127.0.0.1:${SITE_PORT},MAP ${GAME_HOST} 127.0.0.1:${GAME_PORT},` +
      `MAP *.sentry.io 127.0.0.1:${REPORTS_PORT},MAP other.example 127.0.0.1:${OTHER_PORT},MAP * ~NOTFOUND`,
  ],
});

let failures = 0;
const check = (what, ok) => {
  console.log(`${ok ? "ok" : "FAIL"} — ${what}`);
  if (!ok) failures++;
};
const context = await browser.newContext({ viewport: { width: 1280, height: 800 }, ignoreHTTPSErrors: true });
const complaints = [];
await context.addInitScript(() => {
  window.__violations = [];
  document.addEventListener("securitypolicyviolation", (event) =>
    window.__violations.push(`${event.effectiveDirective} ${event.blockedURI}`)
  );
});
context.on("console", (message) => {
  if (message.type() === "error") complaints.push(message.text());
});
const violations = (page) => page.evaluate(() => window.__violations);

const page = await context.newPage();
await page.goto(`${SITE}/`);
await page.waitForFunction(() => window.__game, null, { timeout: 20_000 });
await page.fill("#player-name", "Asha");
await page.click("#friends-button");
await page.click("#create-button");
await page.waitForSelector("#lobby-panel:not(.hidden)", { timeout: 15_000 });
for (let bots = 1; bots <= 3; bots++) {
  await page.click("#add-bot");
  await page.waitForFunction((count) => window.__game.state().members.length === count, bots + 1);
}
await page.click("#start-game");
const deadline = Date.now() + 150_000;
let phase = "";
while (Date.now() < deadline && phase !== "hand-finished") {
  phase = await page.evaluate(() => {
    const table = window.__game;
    const model = table.state();
    const asked = model.pendingRequest?.kind;
    if (asked === "bid") model.pendingRequest.minBid <= 16 ? table.bid(16) : table.pass();
    if (asked === "trump") table.trump("spades");
    if (asked === "play") table.play(table.legalCards()[0]);
    return model.phase;
  });
  await page.waitForTimeout(250);
}
check("a whole hand is played", phase === "hand-finished");
const cards = await page.evaluate(() => document.querySelector("#app canvas").width > 0);
check("the table is drawn", cards);
await page.waitForTimeout(1500);
await page.evaluate(() => setTimeout(() => { throw new Error("made by the headers test"); }));
await page.waitForTimeout(3000);
check(`an error report gets out (${reports})`, reports > 0);
check(`nothing on the game's page is blocked ${JSON.stringify(await violations(page))}`, (await violations(page)).length === 0);

const pages = readdirSync(DIST, { recursive: true, encoding: "utf8" }).filter((path) => path.endsWith("/index.html"));
const text = await context.newPage();
const blocked = [];
for (const path of pages) {
  await text.goto(`${SITE}/${path.replace("index.html", "")}`, { waitUntil: "networkidle" });
  if (path.startsWith("points/")) {
    check("the points counter's own script runs", (await text.locator("#counter .grid button").count()) === 16);
  }
  blocked.push(...(await violations(text)).map((violation) => `${path}: ${violation}`));
}
check(`nothing on the other ${pages.length} pages is blocked ${JSON.stringify(blocked)}`, blocked.length === 0);
const unexpected = complaints.filter((message) => !message.includes("made by the headers test"));
check(`no errors in the console ${JSON.stringify(unexpected)}`, unexpected.length === 0);

// What the headers are for.
const stopped = await text.evaluate(async () => {
  const tag = document.createElement("script");
  tag.textContent = "window.__ran = true";
  document.body.append(tag);
  const sent = await fetch("https://other.example/").then(() => true, () => false);
  return !window.__ran && !sent;
});
check("a script put into the page doesn't run, and can't send anything away", stopped);
await text.goto("https://other.example/");
await text.waitForTimeout(1500);
const framed = text.frames().find((frame) => frame !== text.mainFrame());
check("another site can't show the game in a frame", !(await framed.locator("#start-screen").count().catch(() => 0)));

await browser.close();
for (const server of [site, reporter, other]) server.closeAllConnections();
[site, game, reporter, other].forEach((server) => server.close());
console.log(failures ? `\n${failures} check(s) failed` : "\nall security header checks passed");
process.exit(failures ? 1 : 0);
