import { describe, expect, it } from "vitest";
import { domainMove } from "./domain-move";

const CHROME = "Mozilla/5.0 (Linux; Android 14) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Mobile Safari/537.36";
const GOOGLEBOT = "Mozilla/5.0 (compatible; Googlebot/2.1; +http://www.google.com/bot.html)";
const WHATSAPP = "WhatsApp/2.24.1.6 A";
const move = (url: string, agent = CHROME) => domainMove(new URL(url), agent);

describe("domain move", () => {
  it("leaves the new name alone", () => {
    expect(move("https://28.corrodedlabs.com/rules/")).toBe("pass");
    expect(move("https://28.corrodedlabs.com/", GOOGLEBOT)).toBe("pass");
  });

  it("sends every old page to the same page on the new name, query and all", () => {
    expect(move("https://respawnfi.com/rules/")).toEqual({ redirect: "https://28.corrodedlabs.com/rules/" });
    expect(move("https://www.respawnfi.com/hi/rules/")).toEqual({ redirect: "https://28.corrodedlabs.com/hi/rules/" });
    expect(move("https://respawnfi.com/points/?x=1")).toEqual({ redirect: "https://28.corrodedlabs.com/points/?x=1" });
  });

  it("unconditionally 301-redirects browsers, crawlers and link previews from the old home page", () => {
    expect(move("https://respawnfi.com/")).toEqual({ redirect: "https://28.corrodedlabs.com/" });
    expect(move("https://www.respawnfi.com/")).toEqual({ redirect: "https://28.corrodedlabs.com/" });
    expect(move("https://respawnfi.com/?join=Diwali%20night")).toEqual({
      redirect: "https://28.corrodedlabs.com/?join=Diwali%20night",
    });
    expect(move("https://respawnfi.com/", GOOGLEBOT)).toEqual({ redirect: "https://28.corrodedlabs.com/" });
    expect(move("https://respawnfi.com/?join=Diwali%20night", WHATSAPP)).toEqual({
      redirect: "https://28.corrodedlabs.com/?join=Diwali%20night",
    });
  });

  it("keeps the Android assetlinks check answering directly on the old name", () => {
    expect(move("https://respawnfi.com/.well-known/assetlinks.json", GOOGLEBOT)).toBe("pass");
    expect(move("https://respawnfi.com/.well-known/assetlinks.json", CHROME)).toBe("pass");
  });
});
