import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";
import { MAX_ROOM_CHARS, displayRoom, invitePreview } from "./invite-preview.ts";

const ORIGIN = "https://28.corrodedlabs.com";
const page = readFileSync(new URL("../../index.html", import.meta.url), "utf8");

const meta = (html: string, attribute: string, key: string): string[] =>
  [...html.matchAll(new RegExp(`<meta ${attribute}="${key}" content="([^"]*)"`, "g"))].map(
    (match) => match[1]
  );

describe("invitePreview", () => {
  it("rewrites the og tags of the real page for the room", () => {
    const html = invitePreview(page, "Diwali night", ORIGIN);
    expect(meta(html, "property", "og:title")).toEqual(["Join my table “Diwali night” · Twenty-Eight"]);
    expect(meta(html, "property", "og:description")).toEqual([
      "Tap to take your seat at a game of 28. Free, no signup.",
    ]);
    expect(meta(html, "property", "og:url")).toEqual(["https://28.corrodedlabs.com/?join=Diwali%20night"]);
    expect(meta(html, "property", "og:image")).toEqual(["https://28.corrodedlabs.com/og-invite.jpg"]);
    expect(meta(html, "property", "og:image:width")).toEqual(["1200"]);
    expect(meta(html, "property", "og:image:alt")).toHaveLength(1);
  });

  it("adds the twitter tags once, inside <head>", () => {
    const html = invitePreview(page, "abc", ORIGIN);
    expect(meta(html, "name", "twitter:title")).toEqual(["Join my table “abc” · Twenty-Eight"]);
    expect(meta(html, "name", "twitter:image")).toEqual(["https://28.corrodedlabs.com/og-invite.jpg"]);
    expect(meta(html, "name", "twitter:card")).toEqual(["summary_large_image"]);
    expect(html.indexOf("twitter:title")).toBeLessThan(html.indexOf("</head>"));
  });

  it("leaves everything else alone", () => {
    const html = invitePreview(page, "abc", ORIGIN);
    const strip = (text: string) =>
      text.replace(/\s*<meta (property|name)="(og|twitter):[^>]*>/g, "");
    expect(strip(html)).toEqual(strip(page));
    expect(html).toContain("<title>28 Card Game Online Free: Play Twenty-Eight (Thuruppu) with Friends</title>");
  });

  it("escapes a hostile room name", () => {
    const room = `"><script>alert('x')</script>&`;
    const html = invitePreview(page, room, ORIGIN);
    expect(html).not.toContain("<script>alert");
    expect(meta(html, "property", "og:title")).toEqual([
      "Join my table “&quot;&gt;&lt;script&gt;alert(&#39;x&#39;)&lt;/script&gt;&amp;” · Twenty-Eight",
    ]);
    expect(meta(html, "property", "og:url")).toEqual([
      "https://28.corrodedlabs.com/?join=%22%3E%3Cscript%3Ealert(&#39;x&#39;)%3C%2Fscript%3E%26",
    ]);
  });

  it("keeps $ patterns in a room name literal", () => {
    const html = invitePreview(page, "$& $1 $'", ORIGIN);
    expect(meta(html, "property", "og:title")).toEqual(["Join my table “$&amp; $1 $&#39;” · Twenty-Eight"]);
  });

  it("returns the page unchanged for a blank room", () => {
    expect(invitePreview(page, "", ORIGIN)).toBe(page);
    expect(invitePreview(page, "  \n\t ", ORIGIN)).toBe(page);
  });
});

describe("displayRoom", () => {
  it("trims and drops control characters", () => {
    expect(displayRoom("  a\u0000b\nc  ")).toBe("abc");
  });

  it("keeps names in any script whole, and drops what turns text around", () => {
    expect(displayRoom("\u202Eമീര ക്ഷേമ 👨‍👩‍👧's table #q7z\u2069")).toBe("മീര ക്ഷേമ 👨‍👩‍👧's table #q7z");
    expect(displayRoom("👨‍👩‍👧".repeat(50))).toBe(`${"👨‍👩‍👧".repeat(MAX_ROOM_CHARS - 1)}…`);
  });

  it("caps long names with an ellipsis, without splitting characters", () => {
    const shown = displayRoom("🂡".repeat(100));
    expect([...shown]).toHaveLength(MAX_ROOM_CHARS);
    expect(shown.endsWith("…")).toBe(true);
    expect(displayRoom("x".repeat(MAX_ROOM_CHARS))).toBe("x".repeat(MAX_ROOM_CHARS));
  });
});
