// Netlify edge function: requests to the old name, respawnfi.com, move to 28.corrodedlabs.com. See
// ../lib/domain-move.ts for what moves and what stays. Requests to the new name pass straight through.
import { domainMove } from "../lib/domain-move.ts";

export default (request: Request): Response | undefined => {
  const move = domainMove(new URL(request.url), request.headers.get("user-agent") ?? "");
  if (move === "pass") return undefined;
  return new Response(null, { status: 301, headers: { location: move.redirect } });
};

// Alphabetically before invite-preview, so it runs first on /.
export const config = { path: "/*" };
