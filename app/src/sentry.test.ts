import { afterEach, expect, it, vi } from "vitest";

const sentry = vi.hoisted(() => ({ init: vi.fn(), captureException: vi.fn(), scopes: [] as Array<(event: object) => object> }));
vi.mock("@sentry/browser", () => {
  const integration = (name: string) => (options?: object) => ({ name, options });
  return {
    init: sentry.init,
    captureException: sentry.captureException,
    withScope: (run: (scope: object) => void) =>
      run({ setTag: () => {}, addEventProcessor: (f: (event: object) => object) => sentry.scopes.push(f) }),
    ...Object.fromEntries(
      ["eventFilters", "functionToString", "browserApiErrors", "breadcrumbs", "globalHandlers", "linkedErrors",
        "dedupe", "httpContext", "browserTracing"].map((name) => [`${name}Integration`, integration(name)])
    ),
  };
});

afterEach(() => {
  vi.unstubAllEnvs();
  vi.unstubAllGlobals();
});

it("reports the errors from before it loaded, with their own time, and names the release", async () => {
  const error = new Error("while starting");
  const page = { __earlyErrors: [{ at: 5000, error }] as unknown };
  vi.stubGlobal("window", page);
  vi.stubEnv("VITE_SENTRY_DSN", "http://key@localhost:1/1");
  await import("./sentry");

  const options = sentry.init.mock.calls[0][0];
  expect(options.release).toMatch(/^twenty-eight-web@([0-9a-f]{40}|unknown)$/);
  expect(options.defaultIntegrations).toBe(false);
  expect(sentry.captureException).toHaveBeenCalledExactlyOnceWith(error, expect.anything());
  expect(sentry.scopes[0]({})).toEqual({ timestamp: 5 });
  expect(page.__earlyErrors).toBeNull(); // the page stops keeping them
});
