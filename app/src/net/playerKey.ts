// The secret that proves a player ID is ours, so knowing or guessing the ID isn't enough to take our seat.
// It's made on this device, goes only to the game server (which keeps
// a hash of it) and is never shown or logged.
export const PLAYER_KEY_KEY = "game28-player-key";

function freshKey(): string {
  const bytes = crypto.getRandomValues(new Uint8Array(16));
  return Array.from(bytes, (byte) => byte.toString(16).padStart(2, "0")).join("");
}

// storage unavailable (private mode): like the ID, the key lasts one page load
let unsavedKey: string | null = null;

export function persistentPlayerKey(): string {
  try {
    const existing = localStorage.getItem(PLAYER_KEY_KEY);
    if (existing) return existing;
    const fresh = unsavedKey ?? freshKey();
    unsavedKey = fresh;
    localStorage.setItem(PLAYER_KEY_KEY, fresh);
    return fresh;
  } catch {
    unsavedKey ??= freshKey();
    return unsavedKey;
  }
}
