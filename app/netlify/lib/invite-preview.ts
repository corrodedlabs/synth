// Turns the home page's link preview into an invite: an invite link (/?join=ROOM) pasted into WhatsApp
// should say whose table it is, not just what the game is. Pure, so it runs under both the Netlify edge
// function (Deno) and vitest. The <title> and the page itself stay as they are.

export const MAX_ROOM_CHARS = 40;

// The room as it may be shown: trimmed, control characters dropped, at most MAX_ROOM_CHARS characters.
// Empty when there is nothing left to show.
export function displayRoom(room: string): string {
  const clean = room.replace(/[\u0000-\u001f\u007f-\u009f]/g, "").trim();
  const chars = [...clean];
  return chars.length > MAX_ROOM_CHARS
    ? `${chars.slice(0, MAX_ROOM_CHARS - 1).join("").trimEnd()}…`
    : clean;
}

export function escapeHtml(text: string): string {
  return text
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;")
    .replace(/'/g, "&#39;");
}

// The page with its og: and twitter: preview tags rewritten for the room, or the page unchanged when
// the room is blank. `origin` is the site's, like https://28.corrodedlabs.com.
export function invitePreview(html: string, room: string, origin: string): string {
  const shown = displayRoom(room);
  if (!shown) return html;
  const title = `Join my table “${shown}” · Twenty-Eight`;
  const description = "Tap to take your seat at a game of 28. Free, no signup.";
  const url = `${origin}/?join=${encodeURIComponent(room.trim())}`;
  const image = `${origin}/og-invite.jpg`;
  const alt =
    "The number 28 in a brush circle above the jack, nine, ace and ten, with the words " +
    "Twenty-Eight, you're invited to a table.";
  const tags: [string, string, string][] = [
    ["property", "og:title", title],
    ["property", "og:description", description],
    ["property", "og:url", url],
    ["property", "og:image", image],
    ["property", "og:image:alt", alt],
    ["name", "twitter:title", title],
    ["name", "twitter:description", description],
    ["name", "twitter:image", image],
  ];
  return tags.reduce((page, [attribute, key, value]) => setMeta(page, attribute, key, value), html);
}

// Sets one <meta> tag's content, adding the tag at the end of <head> when the page has none.
function setMeta(html: string, attribute: string, key: string, value: string): string {
  const tag = `<meta ${attribute}="${key}" content="${escapeHtml(value)}" />`;
  const existing = new RegExp(`<meta\\s+${attribute}="${key.replace(/[.:]/g, "\\$&")}"[^>]*>`, "i");
  if (existing.test(html)) return html.replace(existing, () => tag);
  const head = html.search(/<\/head>/i);
  return head < 0 ? html : `${html.slice(0, head)}  ${tag}\n  ${html.slice(head)}`;
}
