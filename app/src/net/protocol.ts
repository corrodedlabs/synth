// Typed encode/decode for the Racket server's s-expression protocol.
// Player indices in ServerEvents are *server* seat indices (positions in the
// server's players list); GameSession translates them to view indices.

import { CardModel, Rank, Suit } from "../game/GameModel";
import { assocValue, isSym, Pair, parseSExpr, Prefab, SExpr, SHash, Sym, sym, writeSExpr } from "./sexpr";

// --- card mapping (mirrors deck generation in game.rkt) ---

const RANK_TO_NAME: Record<Rank, string> = {
  J: "jack", Q: "queen", K: "king", A: "ace",
  "10": "ten", "9": "nine", "8": "eight", "7": "seven",
};

const NAME_TO_RANK: Record<string, Rank> = Object.fromEntries(
  Object.entries(RANK_TO_NAME).map(([rank, name]) => [name, rank as Rank])
);

// game.rkt's numeric rank doubles as trick strength: J > 9 > A > 10 > K > Q > 8 > 7
const RANK_TO_NUM: Record<Rank, number> = {
  J: 7, "9": 6, A: 5, "10": 4, K: 3, Q: 2, "8": 1, "7": 0,
};

const RANK_TO_POINTS: Record<Rank, number> = {
  J: 3, "9": 2, A: 1, "10": 1, K: 0, Q: 0, "8": 0, "7": 0,
};

const SERVER_TO_SUIT: Record<string, Suit> = {
  heart: "hearts", diamond: "diamonds", club: "clubs", spade: "spades",
};

const SUIT_TO_SERVER: Record<Suit, string> = {
  hearts: "heart", diamonds: "diamond", clubs: "club", spades: "spade",
};

export function cardId(suit: Suit, rank: Rank): string {
  return `${suit}-${rank}`;
}

export function cardPoints(card: CardModel): number {
  return RANK_TO_POINTS[card.rank];
}

export function decodeCard(expr: SExpr): CardModel {
  if (!(expr instanceof Prefab) || expr.name !== "card") {
    throw new Error(`protocol: not a card: ${writeSExpr(expr)}`);
  }
  const [name, , suit] = expr.fields;
  if (!(name instanceof Sym) || !(suit instanceof Sym)) {
    throw new Error(`protocol: malformed card: ${writeSExpr(expr)}`);
  }
  const rank = NAME_TO_RANK[name.name];
  const suitName = SERVER_TO_SUIT[suit.name];
  if (!rank || !suitName) throw new Error(`protocol: unknown card ${name.name}/${suit.name}`);
  return { id: cardId(suitName, rank), suit: suitName, rank };
}

export function encodeCard(card: CardModel): Prefab {
  return new Prefab("card", [
    sym(RANK_TO_NAME[card.rank]),
    RANK_TO_NUM[card.rank],
    sym(SUIT_TO_SERVER[card.suit]),
    RANK_TO_POINTS[card.rank],
  ]);
}

export function decodeSuit(expr: SExpr): Suit | null {
  if (expr instanceof Sym && SERVER_TO_SUIT[expr.name]) return SERVER_TO_SUIT[expr.name];
  return null;
}

// --- server events ---

export type BidValue = number | "pass";

export interface RoomInfo {
  readonly host: string;
  readonly name: string;
  readonly members: readonly string[];
  readonly target: number; // game points this table plays to
}

// Hands each team has won in this match, by server seat; null when a match saved by an older server doesn't say.
export interface HandsWon {
  readonly evens: number;
  readonly odds: number;
}

// Mid-match view for a reconnecting client, straight from the server's
// shadow of the running game. Seats are *server* indices throughout.
export interface MatchSnapshot {
  readonly room: string;
  readonly members: readonly string[];
  readonly yourSeat: number;
  readonly handNumber: number;
  readonly evens: number;
  readonly odds: number;
  readonly target: number;
  readonly stage: "bidding" | "choosing-trump" | "playing" | "between-hands";
  readonly highBid: { readonly value: number; readonly seat: number } | null;
  readonly bidResult: { readonly value: number; readonly seat: number } | null;
  readonly trumpSuit: Suit | null; // only revealed to the bidder pre-exposure
  readonly trumpExposed: boolean;
  readonly yourHand: readonly CardModel[];
  readonly trickLeader: number;
  readonly trick: ReadonlyArray<{ readonly seat: number; readonly card: CardModel }>;
  readonly points: ReadonlyMap<number, number>; // seat → card points taken
  readonly tricks: ReadonlyMap<number, number>; // seat → tricks taken
  readonly lastResult: ServerEvent | null; // hand-result, between hands
  readonly awaiting: number | null; // whose answer the server wants
  readonly turnEndsIn: number | null; // seconds left on the awaited bid, trump or card, when one is due
  readonly nextHandIn?: number; // between hands: seconds until the next one deals itself
  readonly handsWon?: HandsWon;
  readonly vote?: { readonly seat: number; readonly email: string }; // the lost seat the table is voting on
  readonly request: ServerEvent | null; // the pending request, when it is ours
}

// What an invite link's table is up to, from (room-status …): open with seats left, full, its match under
// way or over, closed by its host, or unknown to the server.
export type TableState = "open" | "full" | "playing" | "finished" | "closed" | "gone";
const TABLE_STATES: readonly TableState[] = ["open", "full", "playing", "finished", "closed", "gone"];

export type StandingsWindow = "week" | "all";

export interface StandingsYou {
  readonly rank: number; // 0 when unranked
  readonly name: string;
  readonly named: boolean;
  readonly points: number;
  readonly played: number;
  readonly won: number;
  readonly handsPlayed: number;
  readonly handsWon: number;
}

export interface StandingsRow {
  readonly rank: number;
  readonly name: string;
  readonly points: number;
  readonly played: number;
  readonly won: number;
  readonly handsWon: number;
  readonly isYou: boolean;
}

export interface StandingsData {
  readonly window: StandingsWindow;
  readonly you: StandingsYou;
  readonly rows: readonly StandingsRow[];
}

export type ServerEvent =
  // connect-user was accepted: the server takes our other messages from here on
  | { readonly _tag: "UserConnected" }
  // a newer connection of ours (another tab) has taken over, and this one may no longer play
  | { readonly _tag: "SessionReplaced" }
  // leave-game was read: we are on our way out, or weren't in a match
  | { readonly _tag: "LeaveAnswered" }
  // our name as others see it; "" when what we typed can't be shown
  | { readonly _tag: "NameSet"; readonly name: string }
  // what players call themselves, by the email that messages have for them; "" for no name
  | { readonly _tag: "PlayerNames"; readonly names: ReadonlyArray<readonly [email: string, name: string]> }
  // comes before RoomCreated when the name we asked for was taken: the table's name, for its invite link too
  | { readonly _tag: "TableName"; readonly name: string }
  | { readonly _tag: "RoomCreated" }
  | { readonly _tag: "RoomJoined" }
  | { readonly _tag: "RoomLeft" }
  | { readonly _tag: "RoomClosed" }
  | {
      readonly _tag: "RoomStatus";
      readonly roomName: string;
      readonly state: TableState;
      readonly seated: number;
      readonly target: number;
    }
  | { readonly _tag: "RemovedFromRoom" }
  | { readonly _tag: "ActiveRooms"; readonly rooms: readonly RoomInfo[] }
  | {
      readonly _tag: "StartGameFailed";
      readonly reason: string;
      readonly away?: readonly string[]; // whose connection has dropped, when that is why
    }
  | {
      readonly _tag: "RoomMembers";
      readonly members: readonly string[];
      readonly target?: number; // what the table plays to, when broadcast
      // who sits where, in the seat order the match will use: null is an empty seat
      readonly seats?: readonly (string | null)[];
      readonly away?: readonly string[]; // members whose connection dropped, their seats kept for a while
    }
  | { readonly _tag: "GameStarted" }
  | { readonly _tag: "GameAborted" }
  | { readonly _tag: "HandDealt"; readonly cards: readonly CardModel[] }
  | { readonly _tag: "Turn"; readonly playerIndex: number }
  | { readonly _tag: "BidRequested"; readonly minBid: number }
  | { readonly _tag: "BidPlaced"; readonly playerIndex: number; readonly bid: BidValue }
  | { readonly _tag: "BidResult"; readonly bid: number; readonly playerIndex: number }
  | { readonly _tag: "ChooseTrumpRequested" }
  | { readonly _tag: "TrumpSelected"; readonly suit?: Suit } // the suit reaches only the bidder
  | { readonly _tag: "CardPlayed"; readonly playerIndex: number; readonly card: CardModel }
  | { readonly _tag: "TrumpExposed"; readonly playerIndex: number; readonly suit: Suit }
  | {
      readonly _tag: "PlayRequested";
      readonly cardsPlayed: readonly CardModel[];
      readonly trumpSuit: Suit | null;
      readonly firstSuit: Suit | null;
    }
  | { readonly _tag: "PointsWon"; readonly points: ReadonlyMap<number, number> }
  | {
      // game points after a hand; bidder is a *server* seat index and
      // evens/odds are the server-side teams (seat parity)
      readonly _tag: "HandResult";
      readonly hand: number;
      readonly bidder: number;
      readonly bid: number;
      readonly made: boolean;
      readonly delta: number;
      readonly evens: number;
      readonly odds: number;
      readonly target: number;
      readonly handsWon?: HandsWon;
    }
  | {
      readonly _tag: "MatchOver";
      readonly winner: "evens" | "odds";
      readonly evens: number;
      readonly odds: number;
      readonly hands: number;
      readonly handsWon?: HandsWon;
    }
  | { readonly _tag: "PlayerDisconnected"; readonly email: string; readonly graceSeconds: number }
  | { readonly _tag: "PlayerReconnected"; readonly email: string }
  | { readonly _tag: "EmotePlayed"; readonly seat: number; readonly emote: string }
  // a bid, trump, card or (after a hand-result) the next deal is due from this seat within this many
  // seconds, or the server does it for them
  | { readonly _tag: "TurnTimer"; readonly seat: number; readonly seconds: number }
  // the seat's time ran out: the bid, trump or card the server picks for them follows
  | { readonly _tag: "TimedOut"; readonly seat: number }
  | { readonly _tag: "SeatAbandoned"; readonly seat: number; readonly email: string }
  | {
      readonly _tag: "SeatReplaced";
      readonly seat: number;
      readonly email: string; // the bot now in the seat, or its own player, back before the vote was decided
      readonly members: readonly string[]; // full seat list, post-replacement
    }
  | { readonly _tag: "GameSnapshot"; readonly snapshot: MatchSnapshot }
  | { readonly _tag: "NoRunningGame"; readonly replaced?: true } // replaced: a bot took our seat
  | {
      readonly _tag: "Leaderboard";
      readonly rows: ReadonlyArray<{
        readonly name: string;
        readonly played: number;
        readonly won: number;
      }>;
    }
  | { readonly _tag: "Standings"; readonly standings: StandingsData }
  | {
      // Play online: the forming group, pushed whenever it changes
      readonly _tag: "SearchStatus";
      readonly found: number; // humans in the group, including us
      readonly names: readonly string[]; // their display names
      readonly members: readonly string[]; // their member ids, same order (older servers: none)
      readonly secondsLeft: number; // until bots fill the empty seats
    }
  | { readonly _tag: "SearchCancelled" }
  | PlayerEvent
  | { readonly _tag: "ServerError"; readonly message: string }
  | { readonly _tag: "Disconnected" }
  // a frame that couldn't be read or shown as it arrived (raised by the socket, like Disconnected)
  | { readonly _tag: "Broken"; readonly error: unknown }
  | { readonly _tag: "Ignored"; readonly raw: string };

// Who is here, and invites. Players go by a public id in these, never by their email.
export type PlayerStatus = "available" | "at-table" | "searching" | "in-match" | "away";
const PLAYER_STATUSES: readonly PlayerStatus[] = ["available", "at-table", "searching", "in-match", "away"];

export interface PlayerEntry {
  readonly id: string;
  readonly name: string;
  readonly status: PlayerStatus;
  readonly ago: number; // seconds since they were here; 0 for someone who is
  readonly together: boolean; // we have played a match with them
  readonly invited: boolean; // an invite of ours from the last day is waiting for them
}

export type WaitingInvite = Pick<PlayerEntry, "id" | "name" | "status" | "ago">;

export type PlayerEvent =
  | { readonly _tag: "PlayersOnline"; readonly count: number } // the others we can see
  | {
      readonly _tag: "Players";
      readonly you: { readonly id: string; readonly name: string | null; readonly listed: boolean } | null;
      readonly players: readonly PlayerEntry[];
    }
  | { readonly _tag: "Listed"; readonly listed: boolean }
  // what became of our invite-player or leave-invite: sent, left, or why not
  | { readonly _tag: "InviteResult"; readonly to: string; readonly result: string }
  // and later: accepted, declined, no-answer or closed
  | { readonly _tag: "InviteAnswer"; readonly id: string; readonly answer: string }
  | {
      readonly _tag: "Invited";
      readonly invite: number;
      readonly id: string; // who asks
      readonly name: string;
      readonly table: string;
      readonly seated: number;
      readonly target: number;
      readonly seconds: number; // how long it stands
    }
  | { readonly _tag: "InviteOver"; readonly invite: number }
  | { readonly _tag: "LeftInvites"; readonly invites: readonly WaitingInvite[] }
  | { readonly _tag: "PlayerBlocked"; readonly id: string };

const PLAYER_EVENTS: ReadonlySet<string> = new Set<PlayerEvent["_tag"]>([
  "PlayersOnline", "Players", "Listed", "InviteResult", "InviteAnswer", "Invited", "InviteOver", "LeftInvites", "PlayerBlocked",
]);

export function isPlayerEvent(event: ServerEvent): event is PlayerEvent {
  return PLAYER_EVENTS.has(event._tag);
}

function waitingInvite(expr: SExpr): WaitingInvite[] {
  const id = assocValue(expr, "id");
  const name = assocValue(expr, "name");
  const status = assocValue(expr, "status");
  const ago = assocValue(expr, "ago");
  if (typeof id !== "string" || typeof name !== "string") return [];
  const known = PLAYER_STATUSES.find((one) => status !== undefined && isSym(status, one)) ?? "away";
  return [{ id, name, status: known, ago: typeof ago === "number" ? ago : 0 }];
}

function decodePlayerEvent(head: string, rest: readonly SExpr[]): PlayerEvent | null {
  const [first, second] = rest;
  const field = (name: string) => (first === undefined ? undefined : assocValue(first, name));
  switch (head) {
    case "players-online":
      return typeof first === "number" ? { _tag: "PlayersOnline", count: first } : null;
    case "players": {
      const you = field("you");
      const players = field("players");
      if (!Array.isArray(players)) return null;
      const id = you === undefined ? undefined : assocValue(you, "id");
      const name = you === undefined ? undefined : assocValue(you, "name");
      return {
        _tag: "Players",
        you: typeof id !== "string" || you === undefined ? null : {
          id,
          name: typeof name === "string" ? name : null,
          listed: assocValue(you, "listed") === true,
        },
        players: players.flatMap((entry) =>
          waitingInvite(entry).map((player) => ({
            ...player,
            together: assocValue(entry, "together") === true,
            invited: assocValue(entry, "invited") === true,
          }))
        ),
      };
    }
    case "listed":
      return typeof first === "boolean" ? { _tag: "Listed", listed: first } : null;
    case "invite-result":
      return typeof first === "string" && second instanceof Sym
        ? { _tag: "InviteResult", to: first, result: second.name } : null;
    case "invite-answer":
      return typeof first === "string" && second instanceof Sym
        ? { _tag: "InviteAnswer", id: first, answer: second.name } : null;
    case "invited": {
      const [invite, id, name, table, seated, target, seconds] =
        ["invite", "id", "name", "table", "seated", "target", "seconds"].map(field);
      if (
        typeof invite !== "number" || typeof id !== "string" || typeof name !== "string" || typeof table !== "string" ||
        typeof seated !== "number" || typeof target !== "number" || typeof seconds !== "number"
      ) return null;
      return { _tag: "Invited", invite, id, name, table, seated, target, seconds };
    }
    case "invite-over":
      return typeof first === "number" ? { _tag: "InviteOver", invite: first } : null;
    case "left-invites":
      return Array.isArray(first) ? { _tag: "LeftInvites", invites: first.flatMap(waitingInvite) } : null;
    case "player-blocked":
      return typeof first === "string" ? { _tag: "PlayerBlocked", id: first } : null;
    default:
      return null;
  }
}

function memberName(expr: SExpr): string {
  if (typeof expr === "string") return expr;
  if (expr instanceof Sym) return expr.name;
  throw new Error(`protocol: unexpected room member ${writeSExpr(expr)}`);
}

export function decodeServerEvent(frame: string): ServerEvent | null {
  const trimmed = frame.trim();
  if (trimmed === "" || trimmed === "#<void>") return null;

  let expr: SExpr;
  try {
    expr = parseSExpr(trimmed);
  } catch {
    return { _tag: "Ignored", raw: trimmed };
  }
  return decodeServerExpr(expr, trimmed);
}

// Also used to decode messages embedded inside a game-snapshot (the pending
// request, the between-hands result).
export function decodeServerExpr(expr: SExpr, trimmed = writeSExpr(expr)): ServerEvent | null {
  if (isSym(expr, "user-connected") || isSym(expr, "user-reconnected")) return { _tag: "UserConnected" };
  if (isSym(expr, "not-in-a-game")) return { _tag: "LeaveAnswered" };
  if (isSym(expr, "room-created")) return { _tag: "RoomCreated" };
  if (isSym(expr, "room-joined")) return { _tag: "RoomJoined" };
  if (isSym(expr, "room-left")) return { _tag: "RoomLeft" };
  if (isSym(expr, "search-cancelled")) return { _tag: "SearchCancelled" };
  if (!Array.isArray(expr) || expr.length === 0 || !(expr[0] instanceof Sym)) {
    return { _tag: "Ignored", raw: trimmed };
  }

  const [head, ...rest] = expr;
  const aboutPlayers = decodePlayerEvent((head as Sym).name, rest);
  if (aboutPlayers) return aboutPlayers;
  switch ((head as Sym).name) {
    case "session-replaced":
      return { _tag: "SessionReplaced" };

    case "leaving":
      return { _tag: "LeaveAnswered" };

    case "room-members": {
      const members = rest[1];
      if (!Array.isArray(members)) return { _tag: "Ignored", raw: trimmed };
      const target = rest[2];
      const seats = rest[3];
      return {
        _tag: "RoomMembers",
        members: members.map(memberName),
        ...(typeof target === "number" ? { target } : {}),
        ...(Array.isArray(seats)
          ? { seats: seats.map((seat) => (seat === "" ? null : memberName(seat))) }
          : {}),
        ...(Array.isArray(rest[4]) ? { away: rest[4].map(memberName) } : {}),
      };
    }

    case "game-started":
      return { _tag: "GameStarted" };

    case "game-aborted":
      return { _tag: "GameAborted" };

    case "room-closed":
      return { _tag: "RoomClosed" };

    case "room-status": {
      const [name, state, seated, target] = rest;
      const stateName = state instanceof Sym ? state.name : "";
      if ((typeof name !== "string" && !(name instanceof Sym)) || !TABLE_STATES.includes(stateName as TableState)) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "RoomStatus",
        roomName: memberName(name),
        state: stateName as TableState,
        seated: typeof seated === "number" ? seated : 0,
        target: typeof target === "number" ? target : 0,
      };
    }

    case "removed-from-room":
      return { _tag: "RemovedFromRoom" };

    case "name-set":
      return typeof rest[0] === "string" ? { _tag: "NameSet", name: rest[0] } : { _tag: "Ignored", raw: trimmed };
    case "player-names": {
      const names = (Array.isArray(rest[0]) ? rest[0] : []).flatMap((entry) =>
        Array.isArray(entry) && typeof entry[1] === "string" ? [[memberName(entry[0]), entry[1]] as const] : []
      );
      return { _tag: "PlayerNames", names };
    }
    case "table-name":
      return typeof rest[0] === "string" ? { _tag: "TableName", name: rest[0] } : { _tag: "Ignored", raw: trimmed };
    case "start-game-failed": {
      const reason = rest[0];
      const away = rest[1];
      return {
        _tag: "StartGameFailed",
        reason: reason instanceof Sym ? reason.name : "unknown",
        ...(Array.isArray(away) ? { away: away.map(memberName) } : {}),
      };
    }

    case "active-rooms": {
      const roomList = rest[0];
      if (!Array.isArray(roomList)) return { _tag: "Ignored", raw: trimmed };
      const rooms = roomList.flatMap((entry): RoomInfo[] => {
        const host = assocValue(entry, "host");
        const name = assocValue(entry, "name");
        const members = assocValue(entry, "members");
        const target = assocValue(entry, "target");
        if (typeof name !== "string" && !(name instanceof Sym)) return [];
        return [{
          host: typeof host === "string" || host instanceof Sym ? memberName(host) : "",
          name: memberName(name),
          members: Array.isArray(members) ? members.map(memberName) : [],
          target: typeof target === "number" ? target : 6,
        }];
      });
      return { _tag: "ActiveRooms", rooms };
    }

    case "hand": {
      const cards = rest[1];
      if (!Array.isArray(cards)) return { _tag: "Ignored", raw: trimmed };
      return { _tag: "HandDealt", cards: cards.map(decodeCard) };
    }

    case "turn":
      return { _tag: "Turn", playerIndex: rest[0] as number };

    case "turn-timer": {
      const [seat, seconds] = rest;
      if (typeof seat !== "number" || typeof seconds !== "number") return { _tag: "Ignored", raw: trimmed };
      return { _tag: "TurnTimer", seat, seconds };
    }

    case "timed-out": {
      const seat = rest[0];
      if (typeof seat !== "number") return { _tag: "Ignored", raw: trimmed };
      return { _tag: "TimedOut", seat };
    }

    case "request-bid":
      // the server sends the minimum acceptable bid (16 to open, else high+1)
      return { _tag: "BidRequested", minBid: rest[0] as number };

    case "bid-placed": {
      const bid = rest[1];
      return {
        _tag: "BidPlaced",
        playerIndex: rest[0] as number,
        bid: isSym(bid, "pass") ? "pass" : (bid as number),
      };
    }

    case "bid-result": {
      const result = rest[0];
      if (!(result instanceof Pair)) return { _tag: "Ignored", raw: trimmed };
      return { _tag: "BidResult", bid: result.car as number, playerIndex: result.cdr as number };
    }

    case "choose-trump":
      return { _tag: "ChooseTrumpRequested" };

    case "trump-selected": {
      const suit = decodeSuit(rest[0] ?? false);
      return { _tag: "TrumpSelected", ...(suit === null ? {} : { suit }) };
    }

    case "played": {
      const card = rest[1];
      if (isSym(card, "expose-trump")) {
        const suit = decodeSuit(rest[2] ?? false);
        if (suit === null) return { _tag: "Ignored", raw: trimmed };
        return {
          _tag: "TrumpExposed",
          playerIndex: rest[0] as number,
          suit,
        };
      }
      return {
        _tag: "CardPlayed",
        playerIndex: rest[0] as number,
        card: decodeCard(card),
      };
    }

    case "play-card": {
      const cardsPlayed = assocValue(expr, "cards-played") ?? [];
      const gameState = assocValue(expr, "game-state") ?? [];
      const cards = Array.isArray(cardsPlayed) ? cardsPlayed.map(decodeCard) : [];
      return {
        _tag: "PlayRequested",
        cardsPlayed: cards,
        trumpSuit: decodeSuit(assocValue(gameState, "trump-suit") ?? false),
        firstSuit: decodeSuit(assocValue(gameState, "first-suit") ?? false),
      };
    }

    case "points-won": {
      const hash = rest[0];
      if (!(hash instanceof SHash)) return { _tag: "Ignored", raw: trimmed };
      const points = new Map<number, number>();
      for (const [k, v] of hash.entries) points.set(k as number, v as number);
      return { _tag: "PointsWon", points };
    }

    case "hand-result": {
      const body = rest[0];
      const num = (key: string) => assocValue(body, key);
      const hand = num("hand");
      const bidder = num("bidder");
      const bid = num("bid");
      const delta = num("delta");
      const evens = num("evens");
      const odds = num("odds");
      const target = num("target");
      if (
        typeof hand !== "number" || typeof bidder !== "number" || typeof bid !== "number" ||
        typeof delta !== "number" || typeof evens !== "number" || typeof odds !== "number" ||
        typeof target !== "number"
      ) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "HandResult",
        hand, bidder, bid,
        made: assocValue(body, "made") === true,
        delta, evens, odds, target,
        ...decodeHandsWon(body),
      };
    }

    case "player-disconnected": {
      const email = rest[0];
      const grace = rest[1];
      if (!(typeof email === "string" || email instanceof Sym)) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "PlayerDisconnected",
        email: memberName(email),
        graceSeconds: typeof grace === "number" ? grace : 0,
      };
    }

    case "player-reconnected": {
      const email = rest[0];
      if (!(typeof email === "string" || email instanceof Sym)) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return { _tag: "PlayerReconnected", email: memberName(email) };
    }

    case "no-running-game":
      return { _tag: "NoRunningGame", ...(isSym(rest[0] ?? false, "replaced") ? { replaced: true as const } : {}) };

    case "leaderboard": {
      const body = rest[0];
      if (!Array.isArray(body)) return { _tag: "Ignored", raw: trimmed };
      const rows = body.flatMap((entry) => {
        if (!Array.isArray(entry) || entry.length < 3) return [];
        const [name, played, won] = entry;
        if (!(typeof name === "string" || name instanceof Sym)) return [];
        if (typeof played !== "number" || typeof won !== "number") return [];
        return [{ name: memberName(name), played, won }];
      });
      return { _tag: "Leaderboard", rows };
    }

    case "standings": {
      const standings = decodeStandings(rest[0]);
      return standings ? { _tag: "Standings", standings } : { _tag: "Ignored", raw: trimmed };
    }

    case "emote-played": {
      const seat = rest[0];
      const emote = rest[1];
      if (typeof seat !== "number" || !(emote instanceof Sym)) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return { _tag: "EmotePlayed", seat, emote: emote.name };
    }

    case "seat-abandoned": {
      const seat = rest[0];
      const email = rest[1];
      if (typeof seat !== "number" || !(typeof email === "string" || email instanceof Sym)) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return { _tag: "SeatAbandoned", seat, email: memberName(email) };
    }

    case "seat-replaced": {
      const seat = rest[0];
      const email = rest[1];
      const members = rest[2];
      if (
        typeof seat !== "number" ||
        !(typeof email === "string" || email instanceof Sym) ||
        !Array.isArray(members)
      ) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "SeatReplaced",
        seat,
        email: memberName(email),
        members: members.map(memberName),
      };
    }

    case "game-snapshot": {
      const snapshot = decodeSnapshot(rest[0]);
      return snapshot ? { _tag: "GameSnapshot", snapshot } : { _tag: "Ignored", raw: trimmed };
    }

    case "match-over": {
      const body = rest[0];
      const winner = assocValue(body, "winner") ?? false;
      const evens = assocValue(body, "evens");
      const odds = assocValue(body, "odds");
      const hands = assocValue(body, "hands");
      if (
        !(isSym(winner, "evens") || isSym(winner, "odds")) ||
        typeof evens !== "number" || typeof odds !== "number" || typeof hands !== "number"
      ) {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "MatchOver",
        winner: (winner as Sym).name as "evens" | "odds",
        evens, odds, hands,
        ...decodeHandsWon(body),
      };
    }

    case "search-status": {
      const body = rest[0];
      const found = assocValue(body ?? false, "found");
      const names = assocValue(body ?? false, "names");
      const members = assocValue(body ?? false, "members");
      const secondsLeft = assocValue(body ?? false, "seconds-left");
      if (typeof found !== "number" || typeof secondsLeft !== "number") {
        return { _tag: "Ignored", raw: trimmed };
      }
      return {
        _tag: "SearchStatus",
        found,
        names: Array.isArray(names)
          ? names.flatMap((name) => (typeof name === "string" || name instanceof Sym ? [memberName(name)] : []))
          : [],
        members: Array.isArray(members)
          ? members.flatMap((member) => (typeof member === "string" || member instanceof Sym ? [memberName(member)] : []))
          : [],
        secondsLeft: Math.max(0, secondsLeft),
      };
    }

    case "search-cancelled":
      return { _tag: "SearchCancelled" };

    case "error":
      return { _tag: "ServerError", message: writeSExpr(rest[0] ?? sym("unknown")) };

    default:
      return { _tag: "Ignored", raw: trimmed };
  }
}

// (17 . 1) → { value, seat }; anything else → null
function decodeBidPair(value: SExpr | undefined): { value: number; seat: number } | null {
  if (value instanceof Pair && typeof value.car === "number" && typeof value.cdr === "number") {
    return { value: value.car, seat: value.cdr };
  }
  return null;
}

// The body's hands-won field, or nothing when it is #f or absent.
function decodeHandsWon(body: SExpr | undefined): { handsWon?: HandsWon } {
  const handsWon = assocValue(body ?? false, "hands-won") ?? false;
  const evens = assocValue(handsWon, "evens");
  const odds = assocValue(handsWon, "odds");
  return typeof evens === "number" && typeof odds === "number" ? { handsWon: { evens, odds } } : {};
}

// ((0 . 5) (1 . 0) …) → Map seat → number
function decodeSeatMap(value: SExpr | undefined): Map<number, number> {
  const map = new Map<number, number>();
  if (Array.isArray(value)) {
    for (const entry of value) {
      if (entry instanceof Pair && typeof entry.car === "number" && typeof entry.cdr === "number") {
        map.set(entry.car, entry.cdr);
      }
    }
  }
  return map;
}

function decodeSnapshot(body: SExpr | undefined): MatchSnapshot | null {
  if (!Array.isArray(body)) return null;
  const num = (key: string): number | null => {
    const value = assocValue(body, key);
    return typeof value === "number" ? value : null;
  };
  const room = assocValue(body, "room");
  const members = assocValue(body, "members");
  const stage = assocValue(body, "stage");
  const yourSeat = num("your-seat");
  const handNumber = num("hand-number");
  const evens = num("evens");
  const odds = num("odds");
  const target = num("target");
  const trickLeader = num("trick-leader");
  if (
    !(typeof room === "string" || room instanceof Sym) ||
    !Array.isArray(members) || !(stage instanceof Sym) ||
    yourSeat === null || handNumber === null || evens === null ||
    odds === null || target === null || trickLeader === null
  ) {
    return null;
  }
  const stageName = stage.name;
  if (
    stageName !== "bidding" && stageName !== "choosing-trump" &&
    stageName !== "playing" && stageName !== "between-hands"
  ) {
    return null;
  }

  const yourHandRaw = assocValue(body, "your-hand");
  const yourHand: CardModel[] = [];
  if (Array.isArray(yourHandRaw)) {
    for (const card of yourHandRaw) yourHand.push(decodeCard(card));
  }

  const trickRaw = assocValue(body, "trick");
  const trick: Array<{ seat: number; card: CardModel }> = [];
  if (Array.isArray(trickRaw)) {
    for (const play of trickRaw) {
      if (play instanceof Pair && typeof play.car === "number") {
        trick.push({ seat: play.car, card: decodeCard(play.cdr) });
      }
    }
  }

  const lastResultRaw = assocValue(body, "last-result");
  const lastResult = Array.isArray(lastResultRaw)
    ? decodeServerExpr([sym("hand-result"), lastResultRaw])
    : null;

  const requestRaw = assocValue(body, "request");
  const request = Array.isArray(requestRaw) ? decodeServerExpr(requestRaw) : null;

  const awaitingRaw = assocValue(body, "awaiting");
  const turnEndsInRaw = assocValue(body, "turn-ends-in");
  const nextHandIn = num("next-hand-in");
  const vote = assocValue(body, "vote") ?? false;
  const voteSeat = assocValue(vote, "seat");
  const voteEmail = assocValue(vote, "email");

  return {
    room: memberName(room),
    members: members.map(memberName),
    yourSeat,
    handNumber,
    evens,
    odds,
    target,
    stage: stageName,
    highBid: decodeBidPair(assocValue(body, "high-bid")),
    bidResult: decodeBidPair(assocValue(body, "bid-result")),
    trumpSuit: decodeSuit(assocValue(body, "trump") ?? false),
    trumpExposed: assocValue(body, "trump-exposed") === true,
    yourHand,
    trickLeader,
    trick,
    points: decodeSeatMap(assocValue(body, "points")),
    tricks: decodeSeatMap(assocValue(body, "tricks")),
    lastResult: lastResult && lastResult._tag !== "Ignored" ? lastResult : null,
    awaiting: typeof awaitingRaw === "number" ? awaitingRaw : null,
    turnEndsIn: typeof turnEndsInRaw === "number" ? turnEndsInRaw : null,
    ...(nextHandIn === null ? {} : { nextHandIn }),
    ...decodeHandsWon(body),
    ...(typeof voteSeat === "number" && (typeof voteEmail === "string" || voteEmail instanceof Sym)
      ? { vote: { seat: voteSeat, email: memberName(voteEmail) } }
      : {}),
    request: request && request._tag !== "Ignored" ? request : null,
  };
}

function decodeStandings(body: SExpr | undefined): StandingsData | null {
  if (!Array.isArray(body)) return null;
  const windowExpr = assocValue(body, "window");
  const windowName = windowExpr instanceof Sym ? windowExpr.name : "";
  if (windowName !== "week" && windowName !== "all") return null;

  const youRaw = assocValue(body, "you");
  if (!Array.isArray(youRaw)) return null;
  const youNum = (key: string): number | null => {
    const value = assocValue(youRaw, key);
    return typeof value === "number" ? value : null;
  };
  const youName = assocValue(youRaw, "name");
  const youRank = youNum("rank");
  const youPoints = youNum("points");
  const youPlayed = youNum("played");
  const youWon = youNum("won");
  const youHandsPlayed = youNum("hands-played");
  const youHandsWon = youNum("hands-won");
  if (
    !(typeof youName === "string" || youName instanceof Sym) ||
    youRank === null || youPoints === null || youPlayed === null ||
    youWon === null || youHandsPlayed === null || youHandsWon === null
  ) {
    return null;
  }

  const rowsRaw = assocValue(body, "rows");
  if (!Array.isArray(rowsRaw)) return null;
  const rows: StandingsRow[] = [];
  for (const entry of rowsRaw) {
    if (!Array.isArray(entry)) continue;
    const rank = assocValue(entry, "rank");
    const name = assocValue(entry, "name");
    const points = assocValue(entry, "points");
    const played = assocValue(entry, "played");
    const won = assocValue(entry, "won");
    const handsWon = assocValue(entry, "hands-won");
    if (
      typeof rank !== "number" ||
      !(typeof name === "string" || name instanceof Sym) ||
      typeof points !== "number" || typeof played !== "number" ||
      typeof won !== "number" || typeof handsWon !== "number"
    ) {
      continue;
    }
    rows.push({
      rank,
      name: memberName(name),
      points,
      played,
      won,
      handsWon,
      isYou: assocValue(entry, "is-you") === true,
    });
  }

  return {
    window: windowName,
    you: {
      rank: youRank,
      name: memberName(youName),
      named: assocValue(youRaw, "named") === true,
      points: youPoints,
      played: youPlayed,
      won: youWon,
      handsPlayed: youHandsPlayed,
      handsWon: youHandsWon,
    },
    rows,
  };
}

// --- client commands ---

// about players; none says who sends it: the server goes by the connection
export type PlayerCommand =
  // here: the page is being looked at. It also puts us in the list, and asks for invites left for us
  | { readonly _tag: "WatchPlayers"; readonly here: boolean }
  | { readonly _tag: "GetPlayers" }
  | { readonly _tag: "ListMe"; readonly listed: boolean }
  | { readonly _tag: "InvitePlayer"; readonly to: string }
  | { readonly _tag: "DeclineInvite"; readonly invite: number }
  | { readonly _tag: "LeaveInvite"; readonly to: string }
  | { readonly _tag: "SeenLeftInvite"; readonly from: string }
  | { readonly _tag: "BlockPlayer"; readonly id: string };

export type ClientCommand =
  | PlayerCommand
  | { readonly _tag: "ClientHello"; readonly platform: "web"; readonly version: number }
  | { readonly _tag: "SetName"; readonly name: string }
  | { readonly _tag: "ConnectUser"; readonly email: string; readonly picUrl: string; readonly key: string }
  | {
      readonly _tag: "MakeRoom";
      readonly hostEmail: string;
      readonly roomName: string;
      readonly target: number;
    }
  | { readonly _tag: "JoinRoom"; readonly roomName: string; readonly email: string }
  | { readonly _tag: "LeaveRoom"; readonly roomName: string; readonly email: string }
  | {
      readonly _tag: "KickFromRoom";
      readonly roomName: string;
      readonly hostEmail: string;
      readonly targetEmail: string;
    }
  | { readonly _tag: "MakePartner"; readonly roomName: string; readonly hostEmail: string; readonly targetEmail: string }
  | { readonly _tag: "GetActiveRooms" }
  | { readonly _tag: "RoomStatus"; readonly roomName: string }
  | { readonly _tag: "Ping" }
  // our turn to play is now on screen: the server starts our time again from here, once a turn
  | { readonly _tag: "TurnSeen"; readonly email: string }
  | { readonly _tag: "AddBot"; readonly roomName: string; readonly seat?: number }
  | { readonly _tag: "StartGame"; readonly roomName: string }
  | { readonly _tag: "PutBid"; readonly email: string; readonly bid: BidValue }
  | { readonly _tag: "SelectTrump"; readonly email: string; readonly suit: Suit }
  | { readonly _tag: "PlayCard"; readonly email: string; readonly card: CardModel }
  | { readonly _tag: "ExposeTrump"; readonly email: string }
  | { readonly _tag: "NextHand"; readonly email: string }
  | { readonly _tag: "LeaveGame"; readonly email: string }
  | { readonly _tag: "Rejoin"; readonly email: string }
  | { readonly _tag: "SendEmote"; readonly email: string; readonly emote: string }
  | { readonly _tag: "ReplaceWithBot"; readonly email: string }
  | { readonly _tag: "CloseGame"; readonly email: string }
  | { readonly _tag: "GetLeaderboard" }
  | { readonly _tag: "GetStandings"; readonly email: string; readonly window: StandingsWindow }
  // Play online: search, give up, or stop waiting and fill the group with bots
  | { readonly _tag: "FindMatch"; readonly email: string }
  | { readonly _tag: "CancelSearch"; readonly email: string }
  | { readonly _tag: "PlayBotsNow"; readonly email: string };

export function encodeCommand(command: ClientCommand): string {
  switch (command._tag) {
    case "WatchPlayers":
      return writeSExpr([sym("watch-players"), command.here]);
    case "GetPlayers":
      return writeSExpr([sym("get-players")]);
    case "ListMe":
      return writeSExpr([sym("list-me"), command.listed]);
    case "InvitePlayer":
      return writeSExpr([sym("invite-player"), command.to]);
    case "DeclineInvite":
      return writeSExpr([sym("decline-invite"), command.invite]);
    case "LeaveInvite":
      return writeSExpr([sym("leave-invite"), command.to]);
    case "SeenLeftInvite":
      return writeSExpr([sym("seen-left-invite"), command.from]);
    case "BlockPlayer":
      return writeSExpr([sym("block-player"), command.id]);
    case "ClientHello":
      return writeSExpr([sym("client-hello"), command.platform, command.version]);
    case "SetName":
      return writeSExpr([sym("set-name"), command.name]);
    case "ConnectUser":
      return writeSExpr([sym("connect-user"), command.email, command.picUrl, command.key]);
    case "MakeRoom":
      return writeSExpr([sym("make-room"), command.hostEmail, command.roomName, command.target]);
    case "JoinRoom":
      return writeSExpr([sym("join-room"), command.roomName, command.email]);
    case "LeaveRoom":
      return writeSExpr([sym("leave-room"), command.roomName, command.email]);
    case "KickFromRoom":
      return writeSExpr([
        sym("kick-from-room"),
        command.roomName,
        command.hostEmail,
        command.targetEmail,
      ]);
    case "MakePartner":
      return writeSExpr([sym("make-partner"), command.roomName, command.hostEmail, command.targetEmail]);
    case "GetActiveRooms":
      return writeSExpr([sym("get-active-rooms")]);
    case "RoomStatus":
      return writeSExpr([sym("room-status"), command.roomName]);
    case "Ping":
      return writeSExpr([sym("ping")]);
    case "TurnSeen":
      return writeSExpr([sym("turn-seen"), command.email]);
    case "AddBot":
      return writeSExpr(
        command.seat === undefined
          ? [sym("add-bot-to-room"), command.roomName]
          : [sym("add-bot-to-room"), command.roomName, command.seat]
      );
    case "StartGame":
      return writeSExpr([sym("start-game"), command.roomName]);
    case "PutBid":
      return writeSExpr([
        sym("put-bid"),
        command.email,
        command.bid === "pass" ? sym("pass") : command.bid,
      ]);
    case "SelectTrump":
      return writeSExpr([sym("selected-trump"), command.email, sym(SUIT_TO_SERVER[command.suit])]);
    case "PlayCard":
      return writeSExpr([sym("card-played"), command.email, encodeCard(command.card)]);
    case "ExposeTrump":
      return writeSExpr([sym("card-played"), command.email, sym("expose-trump")]);
    case "NextHand":
      return writeSExpr([sym("next-hand"), command.email]);
    case "LeaveGame":
      return writeSExpr([sym("leave-game"), command.email]);
    case "Rejoin":
      return writeSExpr([sym("rejoin"), command.email]);
    case "SendEmote":
      return writeSExpr([sym("emote"), command.email, sym(command.emote)]);
    case "ReplaceWithBot":
      return writeSExpr([sym("replace-with-bot"), command.email]);
    case "CloseGame":
      return writeSExpr([sym("close-game"), command.email]);
    case "GetLeaderboard":
      return writeSExpr([sym("get-leaderboard")]);
    case "GetStandings":
      return writeSExpr([sym("get-standings"), command.email, sym(command.window)]);
    case "FindMatch":
      return writeSExpr([sym("find-match"), command.email]);
    case "CancelSearch":
      return writeSExpr([sym("cancel-search"), command.email]);
    case "PlayBotsNow":
      return writeSExpr([sym("play-bots-now"), command.email]);
  }
}
