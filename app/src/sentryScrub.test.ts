import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { forgetNames, learnNames } from "./ui/PlayerProfile";
import { privateWords, scrubBreadcrumb, scrubEvent, scrubSpan, scrubText } from "./sentryScrub";

const ID = "k3j2x1";
const KEY = "0123456789abcdef0123456789abcdef";
const EMAIL = `asha-rao-${ID}@game.local`;
const TABLE = "Asha Rao's table #q7z";
const PRIVATE = [ID, KEY, "Asha", "Rao", "Birju", "q7z", "game.local"];

const expectClean = (value: unknown) => {
  const sent = JSON.stringify(value).toLowerCase();
  for (const word of PRIVATE) expect(sent).not.toContain(word.toLowerCase());
};

describe("what an error report may carry", () => {
  beforeEach(() => {
    const saved: Record<string, string> = {
      "game28-player-id": ID,
      "game28-player-key": KEY,
      "game28-player-name": "Asha Rao",
      "game28-active-match": EMAIL,
    };
    vi.stubGlobal("localStorage", { getItem: (key: string) => saved[key] ?? null });
    vi.stubGlobal("document", { getElementById: () => ({ value: "Asha Rao" }) });
    vi.stubGlobal("location", { search: `?join=${encodeURIComponent(TABLE)}` });
    vi.stubGlobal("window", {
      __game: { state: () => ({ roomName: TABLE, seatNames: ["Asha Rao", "Birju"], seatMembers: [EMAIL, "bot-1"] }) },
    });
  });
  afterEach(() => vi.unstubAllGlobals());

  it("knows the names at the table, the longest first", () => {
    const words = privateWords();
    expect(words).toEqual(expect.arrayContaining([ID, KEY, "Asha Rao", "Birju", EMAIL, TABLE]));
    expect(words.indexOf(TABLE)).toBeLessThan(words.indexOf("Asha Rao"));
  });

  it("knows the table a reload would go back to", () => {
    vi.stubGlobal("window", {});
    vi.stubGlobal("location", { search: "" });
    vi.stubGlobal("localStorage", {
      getItem: (key: string) => (key === "game28-lobby" ? JSON.stringify({ email: EMAIL, room: TABLE, at: 1 }) : null),
    });
    expect(privateWords()).toContain(TABLE);
  });

  it("knows the match we left and the table whose cards we arranged, and reads past a broken record", () => {
    vi.stubGlobal("window", {});
    vi.stubGlobal("location", { search: "" });
    const saved: Record<string, string> = {
      "game28-lobby": "{broken",
      "game28-left-match": JSON.stringify({ email: "left@example.test", told: false, at: 1 }),
      "game28-card-arrangement": JSON.stringify({ email: "seat@example.test", room: "Diwali night", handNumber: 1 }),
    };
    vi.stubGlobal("localStorage", { getItem: (key: string) => saved[key] ?? null });
    expect(privateWords()).toEqual(expect.arrayContaining(["left@example.test", "seat@example.test", "Diwali night"]));
  });

  it("still scrubs by pattern when the page failed before the game or its storage was ready", () => {
    vi.stubGlobal("window", {});
    vi.stubGlobal("localStorage", { getItem: () => { throw new Error("denied"); } });
    vi.stubGlobal("document", { getElementById: () => null });
    vi.stubGlobal("location", { search: "" });
    expect(privateWords()).toEqual([]);
    expectClean(scrubText(`${EMAIL} ${KEY} at https://x.test/?join=${encodeURIComponent(TABLE)}`, []));
  });

  it("cleans an error with everything in it, and keeps what helps fix it", () => {
    const page = `https://28.corrodedlabs.com/?join=${encodeURIComponent(TABLE)}#handover=${KEY}`;
    const sent = scrubEvent({
      event_id: KEY,
      message: `seat of Birju (${EMAIL}) at ${TABLE}`,
      user: { id: EMAIL },
      extra: { __serialized__: { members: [EMAIL] } },
      contexts: { trace: { trace_id: "t" }, culture: { timezone: "Asia/Kolkata" } },
      request: { url: page, headers: { "User-Agent": "Chrome" } },
      exception: {
        values: [{
          type: "TypeError",
          value: `Birju has no card, key ${KEY}`,
          stacktrace: { frames: [{ filename: page, function: "birjuFree", lineno: 3 }] },
        }],
      },
    });
    const { event_id, exception, ...rest } = sent;
    expect(event_id).toBe(KEY); // Sentry's own ID for the report
    expect(exception.values[0].value).toBe("[removed] has no card, key [removed]");
    expect(exception.values[0].stacktrace.frames[0]).toEqual({
      filename: "https://28.corrodedlabs.com/", function: "birjuFree", lineno: 3,
    });
    expectClean(rest);
    expect(rest.request).toEqual({ url: "https://28.corrodedlabs.com/", headers: { "User-Agent": "Chrome" } });
    expect(rest.contexts).toEqual({ trace: { trace_id: "t" } });
    expect(rest).not.toHaveProperty("user");
    expect(rest).not.toHaveProperty("extra");
  });

  it("drops the server message a protocol error quotes", () => {
    expect(scrubText('protocol: unexpected room member ("Chitra" "x")', [])).toBe("protocol: unexpected room member");
    expect(scrubText('sexpr: unsupported reader syntax at "#a Chitra"', [])).toBe("sexpr: unsupported reader syntax");
  });

  it("keeps which button was pressed, without its label", () => {
    expect(scrubBreadcrumb({ category: "ui.click", message: 'li > button.kick[title="Remove Chitra"][type="button"]' }))
      .toEqual({ category: "ui.click", message: "li > button.kick" });
  });

  it("cleans timings", () => {
    const span = scrubSpan({
      name: `/?join=${encodeURIComponent(TABLE)}`,
      span_id: "s",
      attributes: { "url.full": { type: "string", value: `https://x.test/?join=${encodeURIComponent(TABLE)}` }, n: 3 },
    });
    expectClean(span);
    expect(span).toMatchObject({ name: "/", span_id: "s", attributes: { n: 3 } });
  });

  it("replaces whole words only, in any alphabet", () => {
    expect(scrubText("Al called Also, al. Été été-1", ["Al", "Été"])).toBe("[removed] called Also, [removed]. [removed] [removed]-1");
  });
});

it("takes out a name written as it is in an address", () => {
  expect(scrubText("GET /table/Jos%C3%A9%20K. failed", ["José K."])).toBe("GET /table/[removed] failed");
});

it("drops the variables a stack frame could carry", () => {
  const event = { exception: { values: [{ stacktrace: { frames: [{ function: "seat", vars: { me: "Asha" } }] } }] } };
  expect(JSON.stringify(scrubEvent(event, ["Asha"]))).toBe(
    '{"exception":{"values":[{"stacktrace":{"frames":[{"function":"seat"}]}}]}}'
  );
});

it("still cleans a report when a name ends in half an emoji", () => {
  expect(scrubText("no seat for Asha\ud83d here", ["Asha\ud83d"])).toBe("no seat for [removed] here");
});

describe("names in any script", () => {
  const NAMES = ["മീര", "अनिल कुमार", "محمد علی", "李小龙", "José", "👨‍👩‍👧", "🔥", "Asha 🔥", "Thị Hương", "ക്ഷേമ"];
  it.each(NAMES)("takes out %s, plain or in an address, with accents written either way", (name) => {
    for (const form of [name.normalize("NFC"), name.normalize("NFD")]) {
      const encoded = encodeURIComponent(form);
      const lower = encoded.replace(/%[0-9A-F]{2}/g, (byte) => byte.toLowerCase());
      for (const text of [form, `${form}'s turn`, `no seat for ${form}, sorry`, encoded, lower, `/t/x%20${encoded}%27s`, encoded.replace(/%20/g, "+")]) {
        const clean = scrubText(`at ${text} end`, [name]);
        expect(clean).toContain("[removed]");
        expect(clean).not.toContain(form);
        expect(clean.toLowerCase()).not.toContain(encoded.toLowerCase());
        expect(clean).toMatch(/^at .* end$/);
      }
    }
  });

  it("takes out a name glued to other words, where whole words can't be told", () => {
    expect(scrubText("xമീരംy a🔥b", ["മീര", "🔥"])).not.toMatch(/മീര|🔥/);
  });

  it("takes out a table in an address by its form alone", () => {
    const table = encodeURIComponent("മീര's table #q7z");
    for (const text of [table, table.replace("'", "%27"), table.replace(/%20/g, "+")]) {
      expect(scrubText(`GET /x/${text}`, [])).toBe("GET [removed]");
    }
  });

  it("knows the names the server told us, and leaves the word player alone", () => {
    learnNames([["a@game.local", "ലീല"], ["b@game.local", ""], ["c@game.local", "Player"]]);
    expect(privateWords()).toEqual(["ലീല"]);
    forgetNames();
  });
});
