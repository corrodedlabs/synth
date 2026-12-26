import { describe, expect, it } from "vitest";
import { characters, inSentence, limitName, monogram } from "./nameText";
import { learnNames, forgetNames, memberDisplayName, playerProfile, playerProfiles } from "./PlayerProfile";

const COUNTS: Array<[string, number]> = [
  ["Asha", 4], ["José", 4], ["Jose\u0301", 4], ["മീര", 2], ["ക്ഷേമ", 2], ["क्षमा", 2], ["अनिल", 3],
  ["👨‍👩‍👧‍👦", 1], ["👩🏽‍🚀", 1], ["🇮🇳🇳🇵", 2], ["🏴󠁧󠁢󠁥󠁮󠁧󠁿", 1], ["❤️", 1], ["李小龙", 3], ["", 0],
];

describe("counting characters as people do", () => {
  it.each(COUNTS)("%s", (text, count) => {
    expect(characters(text)).toHaveLength(count);
    expect(characters(text).join("")).toBe(text);
  });
  it.each(COUNTS)("%s, in a browser without Intl.Segmenter", (text, count) => {
    const segmenter = Intl.Segmenter;
    Object.assign(Intl, { Segmenter: undefined });
    try {
      expect(characters(text)).toHaveLength(count);
      expect(characters(text).join("")).toBe(text);
    } finally {
      Object.assign(Intl, { Segmenter: segmenter });
    }
  });
});

it("takes a whole character for the ring", () => {
  expect(["asha", "മീര", "👨‍👩‍👧 X", " élan", ""].map(monogram)).toEqual(["A", "മീ", "👨‍👩‍👧", "É", ""]);
});

it("keeps a name from right to left in its place in a sentence, and leaves others alone", () => {
  expect(inSentence("മീര")).toBe("മീര");
  expect(inSentence("علی")).toBe("\u2068علی\u2069");
});

describe("a name field", () => {
  const field = (value: string) => {
    const heard = new Map<string, (event: unknown) => void>();
    const input = {
      value,
      selectionStart: value.length,
      setSelectionRange() {},
      addEventListener: (type: string, listener: (event: unknown) => void) => void heard.set(type, listener),
    };
    limitName(input as unknown as HTMLInputElement);
    return { input, fire: (type: string, event: unknown = {}) => heard.get(type)?.(event) };
  };

  it("holds 20 characters of any script", () => {
    for (const one of ["a", "👨‍👩‍👧‍👦", "ക്ഷ"]) {
      const { input, fire } = field(one.repeat(25));
      fire("input");
      expect(input.value).toBe(one.repeat(20));
    }
  });

  it("waits for the keyboard to finish a character", () => {
    const { input, fire } = field("മ".repeat(25));
    fire("input", { isComposing: true });
    expect(input.value).toBe("മ".repeat(25));
    fire("compositionend");
    expect(input.value).toBe("മ".repeat(20));
  });
});

it("shows the name the server told us before the letters of the email, and keeps bots off it", () => {
  const email = "player-k3j2x1@game.local";
  expect(memberDisplayName("asha-k3j2x1@game.local")).toBe("asha");
  learnNames([[email, "Asha"]]);
  expect(playerProfile(email)).toMatchObject({ displayName: "Asha", avatar: "A" });
  expect(playerProfiles([email, "bot-7"]).get("bot-7")?.displayName).toBe("Nikhil");
  learnNames([[email, ""]]);
  expect(memberDisplayName(email)).toBe("Player");
  forgetNames();
});
