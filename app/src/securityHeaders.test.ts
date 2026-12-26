import { createHash } from "node:crypto";
import { readFileSync, readdirSync } from "node:fs";
import { describe, expect, it } from "vitest";

const app = new URL("../", import.meta.url);
const read = (path: string) => readFileSync(new URL(path, app), "utf8");
const policy = /Content-Security-Policy = "(.*)"/.exec(read("../netlify.toml"))?.[1] ?? "";
const allowed = (directive: string) =>
  policy.split("; ").find((part) => part.startsWith(`${directive} `))?.split(" ").slice(1) ?? [];

const pages = [
  "index.html",
  ...readdirSync(new URL("public/", app), { recursive: true, encoding: "utf8" })
    .filter((path) => path.endsWith(".html"))
    .map((path) => `public/${path}`),
];

describe("the content security policy in netlify.toml", () => {
  it("lets each page's own inline scripts run, and lists no others", () => {
    const hashes = pages.flatMap((page) =>
      [...read(page).matchAll(/<script>(.*?)<\/script>/gs)].map(
        ([, code]) => `'sha256-${createHash("sha256").update(code).digest("base64")}'`
      )
    );
    expect(allowed("script-src").filter((source) => source.startsWith("'sha256-")).sort()).toEqual(hashes.sort());
  });

  it("lets the site reach the game server it is built for", () => {
    const server = /VITE_SERVER_URL = "(.*)"/.exec(read("../netlify.toml"))![1];
    expect(allowed("connect-src")).toContain(new URL(server).origin);
  });

  it("keeps the site out of other sites' frames", () => {
    expect(allowed("frame-ancestors")).toEqual(["'none'"]);
  });
});

describe("the language links", () => {
  const links = (page: string) =>
    Object.fromEntries(
      [...read(page).matchAll(/<link rel="alternate" hreflang="([\w-]+)" href="https:\/\/28\.corrodedlabs\.com\/(.*?)"/g)].map(
        ([, language, path]) => [language, `public/${path}index.html`]
      )
    );

  it("point back from every page they lead to", () => {
    for (const page of pages) {
      for (const [language, target] of Object.entries(links(page))) {
        expect(Object.values(links(target)), `${page} → ${language} ${target}`).toContain(page);
      }
    }
  });
});
