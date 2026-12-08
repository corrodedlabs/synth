// The game moved from respawnfi.com to 28.corrodedlabs.com. Both names point at this one Netlify site, so
// a request to the old name is answered here. Pure, so it runs under both the Netlify edge function
// (Deno) and vitest.
//
// - /.well-known/ keeps answering on the old name: Android checks assetlinks.json there before it lets
//   the app open respawnfi.com links, and it doesn't follow redirects to do it.
// - A person on the home page gets the page itself. Its first script carries their saved settings
//   (the game28- keys in localStorage, which a browser keeps per site) to the new name, and goes there.
// - Everything else, and every search engine or link-preview bot, gets a permanent redirect to the
//   same path on the new name, so search standing and old links carry over.

export const NEW_ORIGIN = "https://28.corrodedlabs.com";
export const OLD_HOSTS = ["respawnfi.com", "www.respawnfi.com"];

// Crawlers and link-preview fetchers: they run no script, so the home page redirects them outright.
const BOT = /bot|crawl|spider|slurp|facebookexternalhit|whatsapp|telegram|discord|slack|embedly|preview|lighthouse/i;

export type Move = { redirect: string } | "pass";

export function domainMove(url: URL, userAgent: string): Move {
  if (!OLD_HOSTS.includes(url.hostname)) return "pass";
  if (url.pathname.startsWith("/.well-known/")) return "pass";
  // The page's own files: an old page still loading here keeps working until its script moves it on.
  if (/^\/(assets|fonts|textures|icons)\//.test(url.pathname)) return "pass";
  if (url.pathname === "/" && !BOT.test(userAgent)) return "pass";
  return { redirect: `${NEW_ORIGIN}${url.pathname}${url.search}` };
}
