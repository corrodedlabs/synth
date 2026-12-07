// Netlify edge function: an invite link (/?join=ROOM) gets a link preview naming the table. Every other
// request to / passes straight through, and on any error the page goes out as it was.
import { invitePreview } from "../lib/invite-preview.ts";

type Context = { next: () => Promise<Response> };

export default async (request: Request, context: Context): Promise<Response | undefined> => {
  const url = new URL(request.url);
  const room = url.searchParams.get("join");
  if (room === null) return undefined;

  const response = await context.next();
  try {
    const type = response.headers.get("content-type") ?? "";
    if (!response.ok || !type.includes("text/html")) return response;
    const html = await response.clone().text();
    const rewritten = invitePreview(html, room, url.origin);
    if (rewritten === html) return response;
    const headers = new Headers(response.headers);
    headers.delete("content-length");
    headers.delete("etag");
    return new Response(rewritten, { status: response.status, headers });
  } catch (error) {
    console.error("invite-preview:", error);
    return response;
  }
};

export const config = { path: "/" };
