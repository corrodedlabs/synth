// What the browser remembers about the player's place, so a drop or a reload can put it right: the friends'
// table they are waiting at, a match they gave up while offline, and which tab is playing. The running match
// itself is remembered in GameSession.ts. Without storage (private mode) it lasts one page load.

export const LOBBY_KEY = "game28-lobby";
export const LEFT_KEY = "game28-left-match";
const TAB_KEY = "game28-playing-tab";

// Saved elsewhere (GameSession.ts and GameState.ts), but named here because this file imports nothing: the error
// reporter reads them, to take what they hold out of a report, and must not need the game to have started.
// The script at the end of index.html runs before any of this loads, and spells LOBBY_KEY and ACTIVE_MATCH_KEY out.
export const PLAYER_ID_KEY = "game28-player-id";
export const PLAYER_NAME_KEY = "game28-player-name";
export const ACTIVE_MATCH_KEY = "game28-active-match";
export const ARRANGEMENT_KEY = "game28-card-arrangement";

const unsaved = new Map<string, string>();

function read(key: string): string | null {
  try {
    return localStorage.getItem(key);
  } catch {
    return unsaved.get(key) ?? null;
  }
}

function write(key: string, value: string | null) {
  try {
    if (value === null) localStorage.removeItem(key);
    else localStorage.setItem(key, value);
  } catch {
    if (value === null) unsaved.delete(key);
    else unsaved.set(key, value);
  }
}

function readRecord<T>(key: string): T | null {
  try {
    return JSON.parse(read(key) ?? "null") as T | null;
  } catch {
    return null;
  }
}

// --- the friends' table we are waiting at ---

export interface SavedLobby {
  readonly email: string;
  readonly room: string;
  readonly at: number; // when the server last had us there (Date.now())
}

// The server keeps a seat for 5 minutes. A page opened long after that starts afresh, with nothing to explain.
const LOBBY_WORTH_RETURNING_MS = 15 * 60_000;

export function rememberLobby(lobby: { readonly email: string; readonly room: string } | null, now = Date.now()) {
  write(LOBBY_KEY, lobby && JSON.stringify({ email: lobby.email, room: lobby.room, at: now }));
}

export function storedLobby(): SavedLobby | null {
  return readRecord<SavedLobby>(LOBBY_KEY);
}

export function lobbyToReopen(now = Date.now()): SavedLobby | null {
  const saved = storedLobby();
  if (saved && now - saved.at <= LOBBY_WORTH_RETURNING_MS) return saved;
  rememberLobby(null);
  return null;
}

// --- a match we walked out of ---

export interface LeftMatch {
  readonly email: string; // the seat to give up
  readonly at: number;
  readonly told: boolean; // the server has read our leave-game
}

// The server gives up an unfinished match after 6 hours at most, so an older note has nothing left to leave.
const LEFT_UNTOLD_MS = 12 * 3600_000;
// Once told, the server can take a moment to free the seat. After this it's something else that holds us.
const LEFT_TOLD_MS = 5 * 60_000;

export function rememberLeft(email: string, told: boolean, now = Date.now()) {
  write(LEFT_KEY, JSON.stringify({ email, told, at: now }));
}

// Sitting down anywhere proves the match we left is over: the server gives a player one seat. So a note that
// was never delivered goes then, and can't take us out of a later match.
export function forgetLeft() {
  write(LEFT_KEY, null);
}

export function leftMatch(now = Date.now()): LeftMatch | null {
  const left = readRecord<LeftMatch>(LEFT_KEY);
  if (left && now - left.at <= (left.told ? LEFT_TOLD_MS : LEFT_UNTOLD_MS)) return left;
  if (left) forgetLeft();
  return null;
}

// --- which tab is playing ---

const TAB_ID = Math.random().toString(36).slice(2);

export function claimPlaying() {
  write(TAB_KEY, TAB_ID);
}

export function releasePlaying() {
  if (read(TAB_KEY) === TAB_ID) write(TAB_KEY, null);
}

// Another tab has connected since we did, and is still open: reconnecting by ourselves would take its seat.
export function playingInAnotherTab(): boolean {
  const tab = read(TAB_KEY);
  return tab !== null && tab !== TAB_ID;
}
