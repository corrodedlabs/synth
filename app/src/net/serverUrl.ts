// Which game server the page talks to.
//
// A built site talks only to the server it was built for (VITE_SERVER_URL). The page sends the
// player's id and secret key to that server, so a link must never be able to choose another one.
// The development server (npm run dev, and every browser test) also accepts, most specific first:
// ?server=ws://… → ?port=9000 (localhost) → VITE_SERVER_URL → ws://localhost:8081/test.
export const defaultServerUrl = "ws://localhost:8081/test";

export function resolveServerUrl(
  search: string,
  options: { readonly dev: boolean; readonly configured?: string },
): string {
  if (options.dev) {
    const params = new URLSearchParams(search);
    const explicit = params.get("server");
    if (explicit) return explicit;
    const port = params.get("port");
    if (port) return `ws://localhost:${port}/test`;
  }
  return options.configured || defaultServerUrl;
}
