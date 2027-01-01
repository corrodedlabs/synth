import { describe, expect, it } from "vitest";
import { agoWords, resultWords } from "./PlayersScreen";

// Players.kt says the same in the app: PlayersTest.kt.
describe("the players screen's words", () => {
  it("say roughly how long ago", () => {
    expect([59, 60, 3599, 3600, 86_399, 86_400, 13 * 86_400].map(agoWords)).toEqual([
      "just now", "1 min ago", "59 min ago", "1 hour ago", "23 hours ago", "yesterday", "13 days ago",
    ]);
  });

  it("say why an invite came to nothing, and nothing when what shows says it", () => {
    expect(resultWords("declined", "Rohan")).toBe("Rohan can't play just now.");
    expect(resultWords("no-answer", "Rohan")).toBe("No answer from Rohan.");
    expect(["sent", "accepted", "left", "closed"].map((result) => resultWords(result, "Rohan"))).toEqual([null, null, null, null]);
  });
});
