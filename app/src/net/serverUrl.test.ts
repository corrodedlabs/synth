import { describe, expect, it } from "vitest";
import { defaultServerUrl, resolveServerUrl } from "./serverUrl";

const live = "wss://game.example/test";

describe("resolveServerUrl", () => {
  it("a built site ignores a link's server", () => {
    const built = { dev: false, configured: live };
    expect(resolveServerUrl("?server=wss://elsewhere.example/test", built)).toBe(live);
    expect(resolveServerUrl("?port=9000", built)).toBe(live);
    expect(resolveServerUrl("?join=table&server=ws://elsewhere.example", built)).toBe(live);
    expect(resolveServerUrl("", built)).toBe(live);
  });

  it("a site built without a server uses the local default, whatever the link says", () => {
    expect(resolveServerUrl("?server=wss://elsewhere.example/test", { dev: false })).toBe(defaultServerUrl);
  });

  it("the development server takes ?server, then ?port, then the configured server", () => {
    const dev = { dev: true, configured: live };
    expect(resolveServerUrl("?server=ws://localhost:9000/test&port=8082", dev)).toBe("ws://localhost:9000/test");
    expect(resolveServerUrl("?port=8082", dev)).toBe("ws://localhost:8082/test");
    expect(resolveServerUrl("", dev)).toBe(live);
    expect(resolveServerUrl("", { dev: true })).toBe(defaultServerUrl);
  });
});
