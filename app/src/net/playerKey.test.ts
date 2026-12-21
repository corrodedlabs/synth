import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

function fakeStorage(full = false) {
  const saved = new Map<string, string>();
  return {
    getItem: (key: string) => saved.get(key) ?? null,
    setItem: (key: string, value: string) => {
      if (full) throw new Error("storage unavailable");
      saved.set(key, value);
    },
  };
}

// a page load: the module starts again, and only localStorage carries over
async function loadPage() {
  vi.resetModules();
  return (await import("./playerKey")).persistentPlayerKey;
}

describe("persistentPlayerKey", () => {
  beforeEach(() => vi.stubGlobal("localStorage", fakeStorage()));
  afterEach(() => vi.unstubAllGlobals());

  it("is a long random key, the same on every page load", async () => {
    const first = (await loadPage())();
    expect(first).toMatch(/^[0-9a-f]{32}$/);
    expect((await loadPage())()).toBe(first);
  });

  it("differs between devices", async () => {
    const first = (await loadPage())();
    vi.stubGlobal("localStorage", fakeStorage());
    expect((await loadPage())()).not.toBe(first);
  });

  it("lasts the page when nothing can be saved, so a reconnect still works", async () => {
    vi.stubGlobal("localStorage", fakeStorage(true));
    const key = await loadPage();
    expect(key()).toMatch(/^[0-9a-f]{32}$/);
    expect(key()).toBe(key());
  });
});
