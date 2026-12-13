// The game moved from respawnfi.com to 28.corrodedlabs.com. Both names point at this one Netlify site, so
// a request to the old name is answered here. Pure, so it runs under both the Netlify edge function
// (Deno) and vitest.
//
// - /.well-known/ keeps answering on the old name: Android checks assetlinks.json there before it lets
//   the app open respawnfi.com links, and it doesn't follow redirects to do it.
// - Everything else — browsers, Google Search Console verification fetches, search engines, and link
//   previews alike — gets an unconditional permanent 301 redirect to the same path on 28.corrodedlabs.com
//   so search equity and old links consolidate cleanly without User-Agent splitting.

export const NEW_ORIGIN = "https://28.corrodedlabs.com";
export const OLD_HOSTS = ["respawnfi.com", "www.respawnfi.com"];

export type Move = { redirect: string } | "pass";

export function domainMove(url: URL, _userAgent = ""): Move {
  if (!OLD_HOSTS.includes(url.hostname)) return "pass";
  if (url.pathname.startsWith("/.well-known/")) return "pass";
  return { redirect: `${NEW_ORIGIN}${url.pathname}${url.search}` };
}
