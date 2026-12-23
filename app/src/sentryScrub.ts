// Takes players out of error reports. The privacy policy (public/privacy/index.html) promises that no
// player ID, key, name or table name reaches Sentry, so everything sent goes through here.

import { knownNames } from "./ui/PlayerProfile";

const REMOVED = "[removed]";
const SAVED_KEYS = ["game28-player-id", "game28-player-key", "game28-player-name", "game28-active-match"];

// IDs, keys and names this page knows, its own and the other seats'. Patterns alone can't find a name.
export function privateWords(): string[] {
  const words: Array<string | null | undefined> = [];
  try {
    words.push(...SAVED_KEYS.map((key) => localStorage.getItem(key)));
    words.push((JSON.parse(localStorage.getItem("game28-lobby") ?? "{}") as { room?: string }).room);
  } catch {
    // storage unavailable (private mode)
  }
  try {
    words.push((document.getElementById("player-name") as HTMLInputElement | null)?.value);
    words.push(new URLSearchParams(location.search).get("join"));
    const game = (window as unknown as { __game?: { state(): Record<string, unknown> } }).__game;
    const state = game?.state();
    if (state) words.push(...[state.roomName, state.seatNames, state.seatMembers].flat() as string[]);
  } catch {
    // the page failed before the game was ready
  }
  words.push(...knownNames());
  // "Player" stands for no name, and errors are full of the word
  const found = words.filter((word): word is string => typeof word === "string" && !/^\s*(player)?\s*$/i.test(word));
  // the longest first, so a table named after a player goes as a whole
  return [...new Set(found.map((word) => word.trim()))].sort((a, b) => b.length - a.length);
}

// An invite link holds a table's name after ?, and a move from respawnfi.com the saved settings after #.
const withoutQuery = (text: string) => text.replace(/[?#][\w-]+=[^\s"<>]*/g, "");

// A word as it can be written: accents apart from their letters or not, and in the ways an address spells it.
function spellings(word: string): string[] {
  const forms = [word, word.normalize("NFC"), word.normalize("NFD")];
  const inAddress = forms.flatMap((form) => {
    try {
      const encoded = encodeURIComponent(form);
      const strict = encoded.replace(/[!'()*]/g, (sign) => `%${sign.charCodeAt(0).toString(16)}`);
      return [encoded, strict].flatMap((spelt) => [spelt, spelt.replace(/%20/g, "+")]);
    } catch {
      return []; // half an emoji can't be written in an address
    }
  });
  return [...new Set([...forms, ...inAddress])];
}

// Whole words only, in the alphabet where a short name is often part of an ordinary word in an error. In other
// scripts, and next to an emoji, "whole" is hard to tell, so a name goes wherever it is.
// No lookbehind, which older Safari can't read.
const LATIN = "\\p{Script=Latin}\\p{N}";
function pattern(spelt: string): RegExp {
  const literal = spelt.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  const starts = new RegExp(`^[${LATIN}]`, "u").test(spelt) ? `(^|[^${LATIN}]|%[0-9a-f]{2})` : "()";
  const ends = new RegExp(`[${LATIN}]$`, "u").test(spelt) ? `(?![${LATIN}])` : "";
  return new RegExp(`${starts}${literal}${ends}`, "giu");
}

export function scrubText(text: string, words: readonly string[]): string {
  let clean = withoutQuery(text)
    // a page element's own words: a button's label can name a player
    .replace(/\[(?:aria-label|title|alt|name|type)=".*?"\](?=[.[\s>]|$)/g, "")
    // these protocol errors quote the server's message
    .replace(/(not a card|malformed card|unexpected room member|unsupported reader syntax)\b[^]*/, "$1");
  for (const spelt of words.flatMap(spellings)) clean = clean.replace(pattern(spelt), `$1${REMOVED}`);
  return clean
    .replace(/[^\s"'()<>]+@game\.local/gi, REMOVED)
    .replace(/\S*(?:['’]|%27|%E2%80%99)s(?: |\+|%20)table(?: |\+|%20)(?:#|%23)\w+/gi, REMOVED)
    .replace(/\b[0-9a-f]{32}\b/gi, REMOVED);
}

function scrubDeep(value: unknown, words: readonly string[]): unknown {
  if (typeof value === "string") return scrubText(value, words);
  if (Array.isArray(value)) return value.map((item) => scrubDeep(item, words));
  if (value === null || typeof value !== "object") return value;
  return Object.fromEntries(
    Object.entries(value).map(([key, item]) => [
      key,
      // stack frames hold only our own code, and must keep its names to be readable
      key === "stacktrace" ? scrubFrames(item) : scrubDeep(item, words),
    ])
  );
}

function scrubFrames(value: unknown): unknown {
  if (typeof value === "string") return withoutQuery(value);
  if (Array.isArray(value)) return value.map(scrubFrames);
  if (value === null || typeof value !== "object") return value;
  return Object.fromEntries(
    Object.entries(value)
      .filter(([key]) => key !== "vars")
      .map(([key, item]) => [key, scrubFrames(item)])
  );
}

interface Report {
  message?: unknown;
  logentry?: unknown;
  transaction?: unknown;
  exception?: unknown;
  breadcrumbs?: unknown;
  request?: unknown;
  tags?: unknown;
  user?: unknown;
  extra?: unknown;
  contexts?: { trace?: unknown };
}

export function scrubEvent<T extends object>(event: T, words = privateWords()): T {
  const clean = { ...event } as T & Report;
  // whatever object was thrown is copied here, and it could be a game message
  delete clean.extra;
  delete clean.user;
  if (clean.contexts) clean.contexts = clean.contexts.trace ? { trace: clean.contexts.trace } : {};
  for (const field of ["message", "logentry", "transaction", "exception", "breadcrumbs", "request", "tags"] as const) {
    if (clean[field] !== undefined) (clean as Record<string, unknown>)[field] = scrubDeep(clean[field], words);
  }
  return clean;
}

export function scrubSpan<T extends { name?: string; attributes?: unknown }>(span: T, words = privateWords()): T {
  return {
    ...span,
    ...(span.name === undefined ? {} : { name: scrubText(span.name, words) }),
    ...(span.attributes === undefined ? {} : { attributes: scrubDeep(span.attributes, words) }),
  };
}

export function scrubBreadcrumb<T extends object>(crumb: T, words = privateWords()): T {
  return scrubDeep(crumb, words) as T;
}
