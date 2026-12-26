import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";
import { isMatchDecided } from "./HudModel";

const read = (path: string) => readFileSync(new URL(`../../${path}`, import.meta.url), "utf8");

// The text around the match target: the help's list, and each rules page's paragraph after the score table.
const texts = {
  "the help": /<ul id="help-rules"[^>]*>.*?<\/ul>/s.exec(read("index.html"))?.[0],
  ...Object.fromEntries(
    ["rules", "hi/rules", "ml/rules"].map((page) => [
      `/${page}/`,
      /<td>−2<\/td><\/tr>\s*<\/tbody>\s*<\/table>\s*(<p>.*?<\/p>)/s.exec(read(`public/${page}/index.html`))?.[1],
    ])
  ),
};

describe("how a match ends, as the pages tell it", () => {
  it.each(Object.entries(texts))("%s gives both ways for both lengths", (_, text) => {
    for (const target of [2, 6]) {
      expect(isMatchDecided(target, 0, target) && isMatchDecided(-target, 0, target)).toBe(true);
      expect(text).toContain(`<b>+${target}</b>`);
      expect(text).toContain(`<b>−${target}</b>`);
    }
  });
});
