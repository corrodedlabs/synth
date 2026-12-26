import { readFileSync } from "node:fs";
import { expect, it } from "vitest";

const read = (path: string) => readFileSync(new URL(path, import.meta.url), "utf8");
// Comments out of the way: they talk about animations too.
const styles = [read("../../index.html"), read("./feel.css")].join("\n").replace(/\/\*[^]*?\*\//g, "");

// A browser says nothing about an animation it can't find: the element just stays still.
it("every animation the styles ask for has its keyframes", () => {
  const defined = new Set([...styles.matchAll(/@keyframes\s+([\w-]+)/g)].map((match) => match[1]));
  const named = [...styles.matchAll(/\banimation(?:-name)?:([^;}]+)/g)]
    .flatMap((match) => match[1].replace(/\([^()]*\)/g, "").split(","))
    .map((one) => one.trim().split(/\s+/)[0])
    .filter((name) => name !== "none");
  expect(named.length).toBeGreaterThan(20);
  expect([...new Set(named)].filter((name) => !defined.has(name))).toEqual([]);
});
