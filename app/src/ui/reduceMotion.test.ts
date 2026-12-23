import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";

const read = (path: string) => readFileSync(new URL(path, import.meta.url), "utf8");

// GameState puts one class on the page for the player's setting and the device's.
describe("the reduce-motion class", () => {
  it("is the one the styles and the result screen look for", () => {
    const set = /classList\.toggle\("([\w-]+)", pacing\.reducedMotion\)/.exec(read("../game/GameState.ts"))?.[1];
    expect(set).toBe("reduce-motion");
    const used = [
      ...read("./feel.css").matchAll(/\.(reduced?-motion)\b/g),
      ...read("./UiOverlay.ts").matchAll(/contains\("(reduced?-motion)"\)/g),
    ].map((match) => match[1]);
    expect(new Set(used)).toEqual(new Set([set]));
  });
});
