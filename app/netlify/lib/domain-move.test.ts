import { describe, expect, it } from "vitest";
import { domainMove } from "./domain-move";

const move = (url: string) => domainMove(new URL(url));

describe("domain move", () => {
  it("leaves the new name alone", () => {
    expect(move("https://28.corrodedlabs.com/rules/")).toBe("pass");
  });

  it("sends every old page to the same page on the new name, query and all", () => {
    expect(move("https://respawnfi.com/rules/")).toEqual({ redirect: "https://28.corrodedlabs.com/rules/" });
    expect(move("https://www.respawnfi.com/hi/rules/")).toEqual({ redirect: "https://28.corrodedlabs.com/hi/rules/" });
    expect(move("https://respawnfi.com/points/?x=1")).toEqual({ redirect: "https://28.corrodedlabs.com/points/?x=1" });
  });

  it("sends the old home page on, with an invite if it has one", () => {
    expect(move("https://respawnfi.com/")).toEqual({ redirect: "https://28.corrodedlabs.com/" });
    expect(move("https://www.respawnfi.com/")).toEqual({ redirect: "https://28.corrodedlabs.com/" });
    expect(move("https://respawnfi.com/?join=Diwali%20night")).toEqual({
      redirect: "https://28.corrodedlabs.com/?join=Diwali%20night",
    });
  });

  it("keeps the Android assetlinks check answering directly on the old name", () => {
    expect(move("https://respawnfi.com/.well-known/assetlinks.json")).toBe("pass");
  });
});
