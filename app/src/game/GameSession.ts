import { Cause, Effect, Fiber, Queue } from "effect";
import {
  cardPoints,
  decodeServerEvent,
  encodeCommand,
  HandsWon,
  isPlayerEvent,
  PlayerCommand,
  PlayerEvent,
  ServerEvent,
  StandingsData,
  StandingsWindow,
  TableState,
} from "../net/protocol";
import { persistentPlayerKey } from "../net/playerKey";
import { resolveServerUrl } from "../net/serverUrl";
import { connectSocket, GameSocket, SocketError } from "../net/SocketService";
import { reportProblem } from "../reportProblem";
import { inSentence } from "../ui/nameText";
import { forgetNames, isBot, learnNames, memberDisplayName } from "../ui/PlayerProfile";
import {
  CardModel,
  GameAction,
  GameModel,
  PlayerIndex,
  Suit,
  actingHostEmail,
  canExposeTrump,
  initialGameModel,
  isLegalPlay,
} from "./GameModel";
import { GamePacingProfile } from "./GamePacing";
import {
  ACTIVE_MATCH_KEY,
  PLAYER_ID_KEY,
  PLAYER_NAME_KEY,
  claimPlaying,
  forgetLeft,
  leftMatch,
  rememberLeft,
  rememberLobby,
  storedLobby,
} from "./seatMemory";

export interface SessionCallbacks {
  readonly dispatch: (action: GameAction) => void;
  readonly getModel: () => GameModel;
  readonly getPacing: () => GamePacingProfile;
  readonly status: (text: string) => void;
  // A live deal is landing: show the dealer's shuffle (first packet only)
  // and the packets going round. Returns how long to hold our cards back.
  readonly presentDeal: (firstBidder: PlayerIndex, firstPacket: boolean) => number;
  // a table-mate's emote, already translated to a view seat
  readonly emote: (seat: PlayerIndex, emote: string) => void;
  // a bid, trump or card is due from this view seat by deadline (Date.now() milliseconds)
  readonly turnTimer?: (seat: PlayerIndex, deadline: number) => void;
  // the next hand deals itself at this moment unless the host does it first
  readonly dealTimer?: (deadline: number) => void;
  // this view seat's time ran out: what the server picks for them follows
  readonly timedOut?: (seat: PlayerIndex) => void;
  // the server dealt the next hand, which was ours to deal
  readonly dealtForUs?: () => void;
  // our name as others see it, for what was typed; "" when it can't be shown
  readonly nameSet?: (name: string, typed: string) => void;
  // why a card came back to the hand
  readonly cardReturned?: (reason: string) => void;
  // another tab is playing now: this session is over, and mustn't be started again unasked
  readonly replaced?: (place: SessionPlace) => void;
  // an error stopped the session, which has reported it and let go of its connection
  readonly broken?: () => void;
  // someone abandoned (display name) — show the replace-or-end choice
  readonly seatAbandoned: (name: string) => void;
  // the abandoned seat got a bot (or the decision resolved elsewhere)
  readonly seatResolved: () => void;
  // the standings arrived
  readonly standings: (data: StandingsData) => void;
  // legacy leaderboard fallback
  readonly leaderboard?: (
    rows: ReadonlyArray<{ name: string; played: number; won: number }>
  ) => void;
  // a table we asked to join turned us away (gone or full since the link was opened)
  readonly joinRefused?: (roomName: string) => void;
  // who is here, and invites, which never wait for the table's pacing
  readonly players?: (event: PlayerEvent) => void;
  // the server knows who we are, and hears from us from now on
  readonly connected?: () => void;
}

// Where a session has its player.
export type SessionPlace = "match" | "lobby" | "search" | "none";

// What we asked the server for, or will ask as soon as we are connected.
type SeatRequest =
  | { readonly kind: "create" }
  | { readonly kind: "search" }
  | { readonly kind: "rejoin" }
  // back: a table we were waiting at when the connection dropped
  | { readonly kind: "join"; readonly room: string; readonly back: boolean };

// Identity persists across refreshes so a reconnecting page presents the
// same email and gets its seat back; the active-match key tells the next
// page load that there is a match worth rejoining. Those keys are in
// seatMemory.ts.
const TABLE_TAG_KEY = "game28-table-tag";

function persistentPlayerId(): string {
  const fresh = Math.random().toString(36).slice(2, 8);
  try {
    const existing = localStorage.getItem(PLAYER_ID_KEY);
    if (existing) return existing;
    localStorage.setItem(PLAYER_ID_KEY, fresh);
  } catch {
    // storage unavailable (private mode): identity lasts one page load
  }
  return fresh;
}

// Tells our table from another player's of the same name. It's kept, so an invite link still works when we
// open the table again. Everyone sees it, so it must say nothing about our ID.
function persistentTableTag(): string {
  const fresh = Math.random().toString(36).slice(2, 5).padEnd(3, "0");
  try {
    const existing = localStorage.getItem(TABLE_TAG_KEY);
    if (existing) return existing;
    localStorage.setItem(TABLE_TAG_KEY, fresh);
  } catch {
    // storage unavailable (private mode): the tag lasts one session
  }
  return fresh;
}

// The server knows our ID by another key, so we can't play as it any more: the next session makes a new one.
function forgetPlayerId() {
  try {
    localStorage.removeItem(PLAYER_ID_KEY);
  } catch {
    // nothing was saved, so there is nothing to forget
  }
  rememberActiveMatch(null);
  rememberLobby(null);
  forgetLeft();
}

// the match (email + display name) the previous page load was playing, if any
export function storedActiveMatch(): { email: string; name: string } | null {
  try {
    const email = localStorage.getItem(ACTIVE_MATCH_KEY);
    if (!email) return null;
    return { email, name: localStorage.getItem(PLAYER_NAME_KEY) ?? "Player" };
  } catch {
    return null;
  }
}

export function storedPlayerName(): string | null {
  try {
    const saved = localStorage.getItem(PLAYER_NAME_KEY)?.trim() ?? "";
    if (!saved || saved.toLowerCase() === "player") return null;
    return saved;
  } catch {
    return null;
  }
}

export function savePlayerName(name: string) {
  const clean = name.trim();
  if (!clean || clean.toLowerCase() === "player") return;
  try {
    localStorage.setItem(PLAYER_NAME_KEY, clean);
  } catch {
    // storage unavailable
  }
}

function rememberActiveMatch(email: string | null) {
  try {
    if (email === null) localStorage.removeItem(ACTIVE_MATCH_KEY);
    else localStorage.setItem(ACTIVE_MATCH_KEY, email);
  } catch {
    // refresh-rejoin simply won't be offered
  }
}

// The player gives up on an interrupted match with no connection to say so on: the next one does, first thing.
export function abandonStoredMatch() {
  const interrupted = storedActiveMatch();
  if (interrupted) rememberLeft(interrupted.email, false);
  rememberActiveMatch(null);
}

// the page's game server: see serverUrl.ts, which keeps a link from choosing it on the live site
function serverUrl(): string {
  return resolveServerUrl(window.location.search, {
    dev: import.meta.env.DEV,
    configured: import.meta.env.VITE_SERVER_URL as string | undefined,
  });
}

export interface TableStatus {
  readonly state: TableState;
  readonly seated: number;
}

// Asks the server what an invite link's table is up to, on a socket of its own with no user behind it,
// before the start screen offers to join. null when the server can't say in time: the join button then
// shows as before, and a refused join still lands back on the start screen.
export function checkTable(roomName: string, timeoutMs = 4000): Promise<TableStatus | null> {
  return new Promise((resolve) => {
    let socket: WebSocket;
    const finish = (status: TableStatus | null) => {
      window.clearTimeout(timer);
      socket.onmessage = socket.onerror = socket.onclose = null;
      socket.close();
      resolve(status);
    };
    const timer = window.setTimeout(() => finish(null), timeoutMs);
    try {
      socket = new WebSocket(serverUrl());
    } catch {
      window.clearTimeout(timer);
      resolve(null);
      return;
    }
    socket.onopen = () => socket.send(encodeCommand({ _tag: "RoomStatus", roomName }));
    socket.onmessage = (message) => {
      const event = decodeServerEvent(String(message.data));
      // the only question on this connection; the answer can spell the same name in another way
      if (event?._tag === "RoomStatus") {
        finish({ state: event.state, seated: event.seated });
      }
    };
    socket.onerror = () => finish(null);
    socket.onclose = () => finish(null);
  });
}

// A connection that has been quiet this long is asked for a sign of life. The question also keeps hosting
// proxies (fly.io) from closing a quiet one. In a match somebody is waiting on us, so we look sooner.
const QUIET_MS = 25_000;
const QUIET_IN_MATCH_MS = 10_000;
const HEARTBEAT = "5 seconds";

// How long the server has to answer before the connection counts as dead. Shorter when the player has just
// come back to the page or the network has just returned: then a dead one is likely, and they are watching.
const ANSWER_WAIT_MS = 5_000;
const ANSWER_WAIT_BACK_MS = 4_000;

// How long the server may take to say who we are once a connection is open. It holds everyone back for a
// moment while it restores matches after a restart.
const WELCOME_WAIT = "10 seconds";

// Tries before a player who has just pressed something is told we can't get through. A running match or a
// waiting table is retried for as long as it takes: see GameState.
const CONNECT_TRIES = 3;

// Seconds we wait for the server to free the seat of a match we have just left before sitting down elsewhere.
const LEAVE_TRIES = 20;

const PROTOCOL_VERSION = 3;

const NO_ANSWER = "The game isn't answering. Check your connection and try again.";

// Say something only about a table we sit at. They still arrive for a match we left, or haven't rejoined yet.
const TABLE_EVENTS: ReadonlySet<ServerEvent["_tag"]> = new Set<ServerEvent["_tag"]>([
  "GameStarted", "HandDealt", "Turn", "BidRequested", "BidPlaced", "BidResult", "ChooseTrumpRequested",
  "TrumpSelected", "TrumpExposed", "CardPlayed", "PlayRequested", "PointsWon", "HandResult", "MatchOver",
  "TimedOut", "SeatAbandoned", "SeatReplaced", "PlayerDisconnected", "PlayerReconnected",
]);

const CONNECT_REFUSALS: Record<string, string> = {
  "wrong-player-key": "This device couldn't be matched to your player, so you'll start as a new one. Try again.",
  "too-many-players": "Too many new players from your network just now. Try again in a few minutes.",
};

// A card sent this close to the deadline could cross the one the server plays for us.
const TURN_MARGIN_MS = 400;

const MAX_PLAYERS = 4;

// A little over the server's gap between one player's emotes. Two taps this far apart can still reach it
// closer together on a bad connection, and it would drop the second after we had already shown it.
const EMOTE_GAP_MS = 300;

function timeWords(seconds: number): string {
  const minutes = Math.round(seconds / 60);
  return seconds < 60 ? `${seconds} seconds` : minutes === 1 ? "a minute" : `${minutes} minutes`;
}

function startRefusedNote(away: readonly string[]): string {
  const names = away.length > 1 ? `${away.slice(0, -1).join(", ")} and ${away[away.length - 1]}` : away[0];
  return `${names} ${away.length > 1 ? "are" : "is"} away. Wait for them, or remove them from the table.`;
}

export class GameSession {
  private socket: GameSocket | null = null;
  private fiber: Fiber.RuntimeFiber<void, SocketError> | null = null;
  private myServerIndex = 0;
  // the same, as soon as the server says it: events wait their turn in the queue, and clocks don't
  private seatNow: number | null = null;
  // the hand is over and the next isn't dealt, going by what has arrived: a clock is then for the deal
  private betweenHands = false;
  private inRoom = false;
  // connected, and the server knows who we are
  private ready = false;
  // the last thing asked for before that; and what we have asked the server for since
  private wanted: SeatRequest | null = null;
  private asked: SeatRequest | null = null;
  private standingsWanted = false;
  private leaveTries = 0;
  // leave-game is sent, and only its answer still matters
  private leaving = false;
  private ended = false;
  // the server refused our card: its snapshot is on the way to put the hand right
  private correcting: { readonly reason: string; readonly mustTrump: boolean } | null = null;
  private askedNextHand = false;
  // named as away in the refusal of our start; the server says it again right after, in the words older apps know
  private saidAway: readonly string[] = [];
  // Play online: the server has us in its pool, and has not seated us yet
  private searching = false;
  private joinedRoomName: string | null = null;
  private cardsInTrick = 0;
  private trickPoints = 0;
  private pointsTaken = [0, 0, 0, 0]; // accumulated per view index
  private locallyPlayed = new Set<string>();
  // when our awaited card is due (Date.now() milliseconds), stamped as the frame arrives rather than when
  // the table's pacing reaches it
  private myDeadline: number | null = null;
  private chosenTrump: Suit | null = null;
  private justExposed = false; // we called for the trump, must trump if able
  private lastEmoteAt = -Infinity;

  readonly email: string;
  // our name as others see it, "Player" without one; until the server says, as it was typed
  displayName: string;
  private typedName: string;
  // new names on their way: a request that comes after one goes once the server has answered
  private naming = 0;
  private renamed = false; // before we were connected
  // the table we host, unless the server had to change its name
  roomName: string;
  // game points the table we create will play to (quick 2 / classic 6)
  tableTarget = 6;
  standingsWindow: StandingsWindow = "week";

  constructor(private callbacks: SessionCallbacks, playerName: string, rejoinEmail?: string) {
    const id = persistentPlayerId();
    // The id alone is the player. The letters are for old apps, which show them, and stay for this connection.
    const slug =
      playerName.trim().toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "") ||
      "player";
    this.typedName = playerName.trim();
    this.displayName = this.typedName || "Player";
    // a rejoining page must present exactly the email that holds the seat
    this.email = rejoinEmail ?? `${slug}-${id}@game.local`;
    this.roomName = this.ownTableName();
    savePlayerName(playerName);
  }

  // Connects. What to do then is asked for as if we were connected already: findMatch(), join() and the rest.
  start() {
    if (this.ended) return;
    this.fiber = Effect.runFork(
      this.program().pipe(
        Effect.catchAll((error) =>
          Effect.sync(() => {
            if (!this.onlyWatching()) this.callbacks.status(error.message);
            this.callbacks.dispatch({ _tag: "PhaseChanged", phase: "idle" });
          })
        ),
        Effect.catchAllCause((cause) =>
          Cause.isInterruptedOnly(cause) ? Effect.void : Effect.sync(() => void this.broke(cause, "connecting"))
        )
      )
    );
  }

  destroy() {
    this.ended = true;
    this.stopFiber();
    this.socket?.close();
    this.socket = null;
  }

  private stopFiber() {
    if (this.fiber) {
      Effect.runFork(Fiber.interrupt(this.fiber));
      this.fiber = null;
    }
  }

  // Away from a table, so we can sit down at one.
  canSitDown(): boolean {
    return !this.inRoom;
  }

  // --- lobby input (called from the UI) ---

  createRoom() {
    this.want({ kind: "create" });
  }

  // Play online: the server forms the group and says how it is going.
  findMatch() {
    if (this.searching) return;
    this.want({ kind: "search" });
  }

  join(roomName: string) {
    this.want({ kind: "join", room: roomName, back: false });
  }

  // Back to the table we were waiting at when the connection dropped.
  returnToTable(roomName: string) {
    this.want({ kind: "join", room: roomName, back: true });
  }

  // Up from a waiting table to sit down at another. The server frees the old seat as it gives us the new one.
  standUp() {
    if (this.inRoom && this.callbacks.getModel().phase === "lobby") this.exitRoom("");
  }

  // Whether the page is being looked at. Invites come to those who are here.
  watchPlayers(here: boolean) {
    this.sendAboutPlayers({ _tag: "WatchPlayers", here });
  }

  sendAboutPlayers(command: PlayerCommand): boolean {
    if (!this.ready || this.leaving || !this.socket?.isOpen()) return false;
    this.socket.send(command);
    return true;
  }

  // Connected for the start screen alone, to show who is here: nobody has asked for anything, so nothing is said
  // about connecting, or about failing to.
  private onlyWatching(): boolean {
    return !this.wanted && !this.asked && !this.searching && !this.standingsWanted && !this.inRoom;
  }

  // Back to a running match.
  rejoin() {
    this.want({ kind: "rejoin" });
  }

  // The last request wins: one made while we are still connecting waits, and is sent once we are.
  private want(request: SeatRequest) {
    if (this.inRoom || this.ended) return;
    if (request.kind === "search") {
      this.searching = true;
      this.callbacks.status("");
      this.callbacks.dispatch({ _tag: "SearchStarted" });
    } else if (this.searching) {
      this.searching = false;
      this.callbacks.dispatch({ _tag: "SearchEnded" });
    }
    this.leaveTries = 0;
    this.wanted = request;
    if (this.ready) claimPlaying();
    if (this.ready && this.naming === 0) this.ask();
  }

  private ask() {
    const request = this.wanted;
    if (!request || !this.socket) return;
    this.wanted = null;
    this.asked = request;
    switch (request.kind) {
      case "create":
        this.socket.send({
          _tag: "MakeRoom",
          hostEmail: this.email,
          roomName: this.roomName,
          target: this.tableTarget,
        });
        break;
      case "search":
        this.socket.send({ _tag: "FindMatch", email: this.email });
        break;
      case "join":
        this.joinedRoomName = request.room;
        this.socket.send({ _tag: "JoinRoom", roomName: request.room, email: this.email });
        this.callbacks.status(request.back ? "" : "Joining the table…");
        break;
      case "rejoin":
        this.callbacks.status("Rejoining your match…");
        this.socket.send({ _tag: "Rejoin", email: this.email });
        break;
    }
  }

  // Back to the start screen at once. Should the group have formed before the
  // server reads this, the room-members that follows still seats us: the
  // server's word on where we are wins.
  cancelSearch() {
    if (!this.searching) return;
    this.searching = false;
    this.callbacks.status("");
    this.callbacks.dispatch({ _tag: "SearchEnded" });
    if (this.ready) this.socket?.send({ _tag: "CancelSearch", email: this.email });
    // still connecting, for nothing now
    else this.callbacks.dispatch({ _tag: "PhaseChanged", phase: "idle" });
  }

  // Stop waiting: whoever is in the group plays, with bots in the empty seats.
  playBotsNow() {
    if (!this.socket || !this.searching) return;
    this.socket.send({ _tag: "PlayBotsNow", email: this.email });
  }

  leaveRoom() {
    const model = this.callbacks.getModel();
    if (!this.socket || !this.inRoom || model.roomName === null) return;
    this.socket.send({ _tag: "LeaveRoom", roomName: model.roomName, email: this.email });
  }

  kick(targetEmail: string) {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.roomName === null) return;
    if (targetEmail === this.email) return;
    this.socket.send({
      _tag: "KickFromRoom",
      roomName: model.roomName,
      hostEmail: this.email,
      targetEmail,
    });
  }

  // The server moves them across from us, and whoever sat there to the seat they leave.
  makePartner(targetEmail: string) {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.roomName === null) return;
    this.socket.send({ _tag: "MakePartner", roomName: model.roomName, hostEmail: this.email, targetEmail });
  }

  addBot(seat?: number) {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.roomName === null || model.members.length >= MAX_PLAYERS) return;
    this.socket.send({ _tag: "AddBot", roomName: model.roomName, seat });
  }

  startGame() {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.roomName === null || model.members.length !== MAX_PLAYERS) return;
    this.socket.send({ _tag: "StartGame", roomName: model.roomName });
    this.callbacks.status("Starting…");
  }

  // --- player input (called from the UI when the server is waiting on us) ---

  submitBid(bid: number | "pass") {
    const model = this.callbacks.getModel();
    if (model.pendingRequest?.kind !== "bid" || !this.socket) return;
    this.socket.send({ _tag: "PutBid", email: this.email, bid });
    this.callbacks.dispatch({ _tag: "RequestCleared" });
  }

  chooseTrump(suit: Suit) {
    const model = this.callbacks.getModel();
    if (model.pendingRequest?.kind !== "trump" || !this.socket) return;
    this.chosenTrump = suit;
    this.socket.send({ _tag: "SelectTrump", email: this.email, suit });
    this.callbacks.dispatch({ _tag: "RequestCleared" });
  }

  playCard(card: CardModel): boolean {
    const model = this.callbacks.getModel();
    if (!this.socket || !isLegalPlay(model, card)) return false;
    // Past the deadline the server is choosing for us: a card sent now would cross the one it plays.
    if (this.myDeadline !== null && Date.now() >= this.myDeadline - TURN_MARGIN_MS) return false;
    this.socket.send({ _tag: "PlayCard", email: this.email, card });
    this.myDeadline = null;
    this.locallyPlayed.add(card.id);
    // Render our own play immediately; the server's broadcast is deduped below.
    this.callbacks.dispatch({ _tag: "CardPlayed", card, playerIndex: 0 });
    this.callbacks.dispatch({ _tag: "RequestCleared" });
    return true;
  }

  exposeTrump() {
    const model = this.callbacks.getModel();
    if (!this.socket || !canExposeTrump(model)) return;
    this.justExposed = true;
    this.socket.send({ _tag: "ExposeTrump", email: this.email });
    this.callbacks.dispatch({ _tag: "RequestCleared" });
  }

  // Acting host only, between hands: ask the server to deal the next one.
  // (The duty moves to the next human if the original host's seat was
  // replaced by a bot.)
  nextHand() {
    const model = this.callbacks.getModel();
    if (
      !this.socket ||
      actingHostEmail(model.members) !== this.email ||
      model.phase !== "hand-finished"
    ) {
      return;
    }
    this.askedNextHand = true;
    this.socket.send({ _tag: "NextHand", email: this.email });
  }

  requestLeaderboard() {
    this.socket?.send({ _tag: "GetLeaderboard" });
  }

  requestStandings(window: StandingsWindow = this.standingsWindow) {
    this.standingsWindow = window;
    if (this.ready) this.socket?.send({ _tag: "GetStandings", email: this.email, window });
    else this.standingsWanted = true;
  }

  // A new name goes out on the connection we have, also during a match. Our email keeps its old letters until the
  // connection ends: the id in it is what the server knows us by.
  rename(playerName: string) {
    const typed = playerName.trim();
    if (this.ended || typed === this.typedName) return;
    this.typedName = typed;
    this.displayName = typed || "Player";
    savePlayerName(typed);
    if (!this.inRoom) this.roomName = this.ownTableName();
    if (!this.ready) {
      this.renamed = true; // the first name may be on its way already
      return;
    }
    this.naming++;
    this.socket?.send({ _tag: "SetName", name: typed });
  }

  private ownTableName() {
    return `${this.displayName}'s table #${persistentTableTag()}`;
  }

  private showNames() {
    const { seatMembers } = this.callbacks.getModel();
    this.callbacks.dispatch({
      _tag: "NamesChanged",
      names: seatMembers && seatMembers.map((member) => memberDisplayName(member, seatMembers)),
    });
  }

  private nameAnswered(name: string) {
    if (this.naming > 0 && --this.naming > 0) return; // a newer one is on its way
    this.displayName = name || "Player";
    // The server tells us our own name only along with a message that has someone else at the table.
    learnNames([[this.email, this.displayName]]);
    if (this.inRoom) this.showNames();
    // the table we are at keeps the name it has
    if (!this.inRoom) this.roomName = this.ownTableName();
    this.callbacks.nameSet?.(name, this.typedName);
    if (this.ready) this.ask();
  }

  // Answer the abandon gate: keep playing with a bot, or end the match.
  resolveAbandon(choice: "replace" | "close") {
    if (!this.socket) return;
    this.socket.send(
      choice === "replace"
        ? { _tag: "ReplaceWithBot", email: this.email }
        : { _tag: "CloseGame", email: this.email }
    );
  }

  // Walking out on purpose: the server aborts the match for everyone at once instead of granting our seat a
  // reconnect grace window. The session ends here, once the server has answered. Until it has, we remember that
  // we left, and the next connection says it again.
  leaveGame() {
    rememberActiveMatch(null);
    rememberLeft(this.email, false);
    if (!this.ready || !this.socket?.isOpen()) return this.destroy();
    this.stopFiber();
    this.leaving = true;
    this.socket.send({ _tag: "LeaveGame", email: this.email });
    setTimeout(() => this.destroy(), 3_000);
  }

  // where this session has its player now, or is taking them
  place(): SessionPlace {
    if (this.searching) return "search";
    const request = this.wanted ?? this.asked;
    if (!this.inRoom) return !request || request.kind === "search" ? "none" : request.kind === "rejoin" ? "match" : "lobby";
    return this.callbacks.getModel().phase === "lobby" ? "lobby" : "match";
  }

  // Test bridge: sever the websocket the way a backgrounded phone's OS
  // does — the close event still fires (unlike destroy()), so the session
  // walks the real disconnected → reconnect-screen → retry path.
  dropConnection() {
    this.socket?.drop();
  }

  // The player is back on the page, or the network is back: a phone may have killed the connection without a
  // word, so ask for a sign of life at once rather than at the next heartbeat.
  nudge() {
    if (this.ready && this.socket?.isOpen()) this.socket.probe(ANSWER_WAIT_BACK_MS);
  }

  // A quick table emote. The server validates it, and we only need to be in a running match for it to
  // mean anything. It shows here at once, so the tap answers without waiting on the network. Returns
  // whether it went.
  sendEmote(emote: string): boolean {
    const phase = this.callbacks.getModel().phase;
    const inMatch =
      phase === "bidding" || phase === "choosing-trump" ||
      phase === "playing" || phase === "hand-finished";
    const now = performance.now();
    if (!this.socket || !inMatch || now - this.lastEmoteAt < EMOTE_GAP_MS) return false;
    this.lastEmoteAt = now;
    this.socket.send({ _tag: "SendEmote", email: this.email, emote });
    this.callbacks.emote(0, emote);
    return true;
  }

  private startTurnClock(seatOnServer: number, seconds: number) {
    const deadline = Date.now() + seconds * 1000;
    if (this.betweenHands) {
      this.myDeadline = null;
      this.callbacks.dealTimer?.(deadline);
      return;
    }
    if (this.seatNow === null) return;
    const seat = ((seatOnServer - this.seatNow + 4) % 4) as PlayerIndex;
    this.myDeadline = seat === 0 ? deadline : null;
    this.callbacks.turnTimer?.(seat, deadline);
  }

  // Sees every event as it arrives. The session holds each one for the table's pacing, and what this returns
  // true for doesn't wait in that line: a clock, an emote (a live reaction rather than part of the game), or
  // another tab taking over.
  private arrived(event: ServerEvent): boolean {
    if (this.ended) return true;
    if (this.leaving) {
      if (event._tag === "LeaveAnswered") {
        if (leftMatch()?.email === this.email) rememberLeft(this.email, true);
        this.destroy();
      }
      return true;
    }
    if (isPlayerEvent(event)) {
      this.callbacks.players?.(event);
      return true;
    }
    switch (event._tag) {
      case "NameSet":
        this.nameAnswered(event.name);
        return true;
      case "Ignored":
        // a server from before names
        if (this.naming > 0 && event.raw === "invalid-request") this.nameAnswered(this.typedName);
        return false;
      case "PlayerNames":
        learnNames(event.names); // before the message that needs them; what shows is drawn again in its turn
        return false;
      case "SessionReplaced":
        this.callbacks.replaced?.(this.place());
        return true;
      case "TurnTimer":
        this.startTurnClock(event.seat, event.seconds);
        return true;
      case "EmotePlayed":
        this.showEmote(event.seat, event.emote);
        return true;
      case "RoomMembers":
        this.seatNow = event.members.indexOf(this.email);
        if (this.seatNow < 0) this.seatNow = null;
        return false;
      case "GameSnapshot":
        this.seatNow = event.snapshot.yourSeat;
        this.betweenHands = event.snapshot.stage === "between-hands";
        return false;
      case "HandResult":
        this.betweenHands = true;
        return false;
      case "HandDealt":
        this.betweenHands = false;
        return false;
      default:
        return false;
    }
  }

  private showEmote(seatOnServer: number, emote: string) {
    // until we are seated (rejoin still restoring), myServerIndex is
    // a default and the bubble would land at the wrong seat
    if (!this.inRoom) return;
    const seat = this.toView(seatOnServer);
    // Our own showed when we sent it.
    if (seat !== 0) this.callbacks.emote(seat, emote);
  }

  // Back to the start screen: reset lobby state so the user can play again
  // on the same connection.
  private exitRoom(message: string) {
    rememberActiveMatch(null);
    rememberLobby(null);
    this.inRoom = false;
    this.roomName = this.ownTableName(); // we may have a new name since the last one
    this.asked = null;
    this.joinedRoomName = null;
    this.myServerIndex = 0;
    this.cardsInTrick = 0;
    this.trickPoints = 0;
    this.pointsTaken = [0, 0, 0, 0];
    this.locallyPlayed.clear();
    this.chosenTrump = null;
    this.justExposed = false;
    this.callbacks.dispatch({ _tag: "RoomLeft" });
    this.callbacks.status(message);
  }

  // --- seat translation: server index <-> view index (0 = us at the bottom) ---

  private toView(serverIndex: number): PlayerIndex {
    return ((serverIndex - this.myServerIndex + 4) % 4) as PlayerIndex;
  }

  private toServer(viewIndex: number): number {
    return (viewIndex + this.myServerIndex) % 4;
  }

  private seatPresentation(members: readonly string[]) {
    const seatMembers = [0, 1, 2, 3].map(
      (view) => members[this.toServer(view)] ?? ""
    );
    return {
      members: seatMembers,
      names: seatMembers.map((member) => memberDisplayName(member, members)),
    };
  }

  // --- session program ---

  private program(): Effect.Effect<void, SocketError> {
    return Effect.gen(this, function* () {
      if (!this.onlyWatching()) {
        if (!this.searching) this.callbacks.dispatch({ _tag: "PhaseChanged", phase: "connecting" });
        this.callbacks.status("Connecting…");
      }

      const socket = yield* this.connectPatiently();
      this.socket = socket;
      this.ready = true;
      const watching = this.onlyWatching();
      if (!watching) claimPlaying();
      yield* Effect.fork(this.heartbeat(socket)); // dies with this fiber when the session ends

      if (!watching) this.callbacks.status("");
      if (this.renamed) {
        this.naming++;
        socket.send({ _tag: "SetName", name: this.typedName });
      }
      if (this.standingsWanted) this.requestStandings();
      this.callbacks.connected?.();
      if (this.naming === 0) this.ask();

      for (;;) {
        const event = yield* Queue.take(socket.events);
        if (this.ended) return;
        const finished = yield* Effect.suspend(() => this.handleEvent(event)).pipe(
          Effect.catchAllCause((cause) =>
            Cause.isInterruptedOnly(cause)
              ? Effect.failCause(cause)
              : Effect.sync(() => this.broke(cause, event._tag))
          )
        );
        if (finished) return;
      }
    });
  }

  // One message we can't handle would leave the table wrong or frozen from then on. So it is reported, and the
  // connection dropped: coming back brings the whole table afresh from the server. Always true: we are done.
  private broke(cause: Cause.Cause<unknown>, what: string): true {
    console.error(`[game] a problem with ${what}: starting over from the server's state`);
    reportProblem(Cause.squash(cause));
    this.socket?.close();
    this.callbacks.broken?.();
    return true;
  }

  // A few tries for someone who has just pressed a button. When we are on the way back to a table, one: GameState
  // keeps at it, with a screen that offers a way out.
  private connectPatiently(): Effect.Effect<GameSocket, SocketError> {
    return Effect.gen(this, function* () {
      for (let tries = 1; ; tries++) {
        const attempt = yield* Effect.either(this.connect());
        if (attempt._tag === "Right") return attempt.right;
        const { refusal } = attempt.left;
        if (refusal !== null && refusal.includes("wrong-player-key")) forgetPlayerId();
        const returning = this.wanted?.kind === "rejoin" || (this.wanted?.kind === "join" && this.wanted.back);
        if (refusal !== null || returning || tries >= CONNECT_TRIES) return yield* Effect.fail(attempt.left);
        if (!this.onlyWatching()) this.callbacks.status("Still connecting…");
        yield* Effect.sleep("1 second");
      }
    });
  }

  private connect(): Effect.Effect<GameSocket, SocketError> {
    return Effect.gen(this, function* () {
      const left = leftMatch();
      if (left && !left.told) yield* this.sayWeLeft(left.email);
      forgetNames(); // the server tells them again on every connection
      return yield* this.introduce(this.email, (event) => this.arrived(event));
    });
  }

  // A match given up while offline is left first, on a connection of its own: its seat may go by the name we
  // played under then.
  private sayWeLeft(email: string): Effect.Effect<void, SocketError> {
    return Effect.gen(this, function* () {
      const socket = yield* this.introduce(email);
      socket.send({ _tag: "LeaveGame", email });
      yield* this.answer(socket, "LeaveAnswered");
      rememberLeft(email, true);
      socket.close();
    }).pipe(
      Effect.catchAll((error) => (error.refusal === null ? Effect.fail(error) : Effect.sync(forgetLeft)))
    );
  }

  // Opens a connection and says who we are. Nothing else may be sent before the server has answered that.
  private introduce(email: string, live?: (event: ServerEvent) => boolean): Effect.Effect<GameSocket, SocketError> {
    return Effect.gen(this, function* () {
      const socket = yield* connectSocket(serverUrl(), live);
      socket.send({ _tag: "ClientHello", platform: "web", version: PROTOCOL_VERSION });
      socket.send({ _tag: "SetName", name: this.typedName });
      socket.send({ _tag: "ConnectUser", email, picUrl: "none", key: persistentPlayerKey() });
      yield* this.answer(socket, "UserConnected");
      return socket;
    });
  }

  // Waits for this answer and drops whatever comes before it. Without it, the connection is closed.
  private answer(socket: GameSocket, tag: ServerEvent["_tag"]): Effect.Effect<void, SocketError> {
    return Effect.gen(this, function* () {
      for (;;) {
        const event = yield* Queue.take(socket.events);
        if (event._tag === tag) return;
        if (event._tag === "ServerError") {
          const known = Object.keys(CONNECT_REFUSALS).find((key) => event.message.includes(key));
          const message = known ? CONNECT_REFUSALS[known] : "The server couldn't let you in. Try again in a moment.";
          return yield* Effect.fail(new SocketError(message, event.message));
        }
        if (event._tag === "Disconnected") return yield* Effect.fail(new SocketError(NO_ANSWER));
      }
    }).pipe(
      Effect.timeoutFail({ duration: WELCOME_WAIT, onTimeout: () => new SocketError(NO_ANSWER) }),
      Effect.onError(() => Effect.sync(() => socket.close()))
    );
  }

  // A connection can die without a word: a phone's network can drop it, and waiting for the browser to notice
  // leaves the table frozen for a minute or more. The server answers every ping, so silence after one means dead.
  private heartbeat(socket: GameSocket): Effect.Effect<never> {
    return Effect.forever(
      Effect.gen(this, function* () {
        yield* Effect.sleep(HEARTBEAT);
        const place = this.place();
        // still waiting there: the first deal forgets the table before the screen has moved on
        if (place === "lobby" && storedLobby()) rememberLobby({ email: this.email, room: this.callbacks.getModel().roomName ?? "" });
        if (this.callbacks.getModel().phase === "finished" || !socket.isOpen()) return;
        const quiet = Date.now() - socket.lastHeard();
        if (quiet < (place === "match" ? QUIET_IN_MATCH_MS : QUIET_MS)) return;
        socket.probe(ANSWER_WAIT_MS);
        yield* Effect.sleep(`${ANSWER_WAIT_MS} millis`);
      })
    );
  }

  // winner: the seat that takes the trick (the next leader), when known.
  private finishTrickIfComplete(winner: PlayerIndex | null): Effect.Effect<void> {
    return Effect.gen(this, function* () {
      if (this.cardsInTrick < 4) return;
      const pacing = this.callbacks.getPacing();
      // Let people read the completed four-card tableau before announcing a
      // winner. The following wait keeps the queued next lead from drawing
      // over the winner highlight and collection sweep.
      yield* Effect.sleep(`${pacing.trickReadMs} millis`);
      this.callbacks.dispatch({ _tag: "TrickEnded", winner, points: this.trickPoints });
      if (winner !== null) this.pointsTaken[winner] += this.trickPoints;
      this.cardsInTrick = 0;
      this.trickPoints = 0;
      yield* Effect.sleep(`${pacing.trickResolveMs} millis`);
    });
  }

  private nameOf(member: string): string {
    return inSentence(memberDisplayName(member, this.callbacks.getModel().members));
  }

  private askForVote(lost: string) {
    const name = this.nameOf(lost);
    this.myDeadline = null;
    this.callbacks.status(`${name} abandoned the match.`);
    this.callbacks.seatAbandoned(name);
  }

  // the hands our side has won, or null when the server doesn't know
  private ourHandsWon(handsWon: HandsWon | undefined): number | null {
    if (!handsWon) return null;
    return this.myServerIndex % 2 === 0 ? handsWon.evens : handsWon.odds;
  }

  // Server events can arrive back-to-back, especially when bots answer
  // immediately. Present one event and hold the queue long enough for the
  // player to perceive it before the next event is rendered.
  private presentThenPause(action: GameAction, durationMs: number): Effect.Effect<void> {
    return Effect.gen(this, function* () {
      this.callbacks.dispatch(action);
      yield* Effect.sleep(`${durationMs} millis`);
    });
  }

  // Between an answer that says our old seat isn't free yet and the next try. Gives up after LEAVE_TRIES.
  private askAgainSoon(request: SeatRequest): Effect.Effect<boolean> {
    return Effect.gen(this, function* () {
      if (++this.leaveTries > LEAVE_TRIES) {
        this.searching = false;
        this.callbacks.status("Your last table is still finishing. Try again in a moment.");
        this.callbacks.dispatch({ _tag: "PhaseChanged", phase: "idle" });
        return true;
      }
      this.callbacks.status("Leaving your last match…");
      yield* Effect.sleep("1 second");
      const calledOff = request.kind === "search" && !this.searching;
      if (calledOff || this.wanted !== null || this.asked !== request) return false;
      // a bot taking our old seat takes it over whole, so say again who we are
      this.socket?.send({ _tag: "ConnectUser", email: this.email, picUrl: "none", key: persistentPlayerKey() });
      this.wanted = request;
      this.ask();
      return false;
    });
  }

  // Asks for the table as the server has it.
  private correctTable(reason: string, mustTrump = false) {
    if (this.correcting) return;
    this.correcting = { reason, mustTrump };
    this.socket?.send({ _tag: "Rejoin", email: this.email });
  }

  // We have a seat at a waiting table: a drop or a reload brings us back to it.
  private satDown(room: string) {
    this.inRoom = true;
    this.asked = null;
    rememberLobby({ email: this.email, room });
    forgetLeft();
  }

  // We are in a running match: a later page load can rejoin it.
  private playing() {
    rememberActiveMatch(this.email);
    rememberLobby(null);
  }

  private handleEvent(event: ServerEvent): Effect.Effect<boolean> {
    const { dispatch } = this.callbacks;
    if (!this.inRoom && TABLE_EVENTS.has(event._tag)) return Effect.succeed(false);
    return Effect.gen(this, function* () {
      switch (event._tag) {
        case "PlayerNames":
          this.showNames();
          return false;

        case "TableName":
          this.roomName = event.name;
          return false;

        case "RoomCreated":
          this.satDown(this.roomName);
          this.myServerIndex = 0;
          dispatch({
            _tag: "RoomEntered",
            roomName: this.roomName,
            members: [this.email],
            isHost: true,
            target: this.tableTarget,
          });
          this.callbacks.status(""); // the lobby's own hint says what to do next
          return false;

        case "SearchStatus":
          if (this.searching) {
            dispatch({
              _tag: "SearchUpdated",
              found: event.found,
              names: event.members.length > 0 ? event.members.map((member) => memberDisplayName(member)) : event.names,
              members: event.members,
              secondsLeft: event.secondsLeft,
            });
          }
          return false;

        case "SearchCancelled":
          // ours was already answered on the spot; this covers a server that ends it
          if (this.asked?.kind === "search") this.asked = null;
          if (this.searching) {
            this.searching = false;
            dispatch({ _tag: "SearchEnded" });
          }
          return false;

        case "RoomMembers": {
          // news of a table that still holds a seat for us, which we haven't asked to go back to
          if (!this.inRoom && this.joinedRoomName === null && this.asked?.kind !== "search") return false;
          this.myServerIndex = event.members.indexOf(this.email);
          const { members, target, seats, away = [] } = event;
          if (this.inRoom) {
            dispatch({ _tag: "MembersChanged", members, target, seats, away });
          } else if (this.myServerIndex >= 0) {
            // our join went through, or Play online found our group: this
            // broadcast is our welcome, and the deal follows
            // (a table we asked to join has its name; only Play online seats us unasked)
            const online = this.joinedRoomName === null;
            const roomName = this.joinedRoomName ?? "Online match";
            this.searching = false;
            this.satDown(roomName);
            if (online) this.playing();
            dispatch({
              _tag: "RoomEntered",
              roomName,
              members,
              // the host comes last, and may be back at their own table
              isHost: !online && members[members.length - 1] === this.email,
              target,
              online,
            });
            if (seats) dispatch({ _tag: "MembersChanged", members, seats, away });
            this.callbacks.status(""); // we're in, and only the host hears "game started" to replace it
          }
          return false;
        }

        case "GameStarted":
          this.callbacks.status("Dealing…");
          return false;

        case "RoomLeft":
          this.exitRoom("You left the table.");
          return false;

        case "RoomClosed":
          if (this.inRoom) this.exitRoom("The host closed the table.");
          return false;

        case "RemovedFromRoom":
          if (this.inRoom) this.exitRoom("The host removed you from the table.");
          return false;

        case "GameAborted":
          // the match we left may end only once we sit at the next table
          if (this.inRoom && !(this.leaveTries > 0 && this.callbacks.getModel().phase === "lobby")) {
            this.exitRoom("A player disconnected — the game was abandoned.");
          }
          return false;

        case "StartGameFailed":
          this.saidAway = event.away ?? [];
          this.callbacks.status(
            event.reason !== "room-not-ready" ? "This game has already started."
            : event.away?.length ? startRefusedNote(event.away.map((member) => this.nameOf(member)))
            : "The table needs 4 players before the game can start."
          );
          return false;

        case "HandDealt": {
          // mark the match rejoinable for a future page load
          this.playing();
          forgetLeft();
          // A deal landing between hands starts the next hand of the match:
          // clear the per-hand session state before the model reset. Played
          // card ids recur across hands, so a stale locallyPlayed entry
          // would swallow a future broadcast.
          if (this.callbacks.getModel().phase === "hand-finished") {
            this.cardsInTrick = 0;
            this.trickPoints = 0;
            this.pointsTaken = [0, 0, 0, 0];
            this.locallyPlayed.clear();
            this.chosenTrump = null;
            this.justExposed = false;
            const ours = actingHostEmail(this.callbacks.getModel().members) === this.email;
            dispatch({ _tag: "HandReset" });
            if (ours && !this.askedNextHand) this.callbacks.dealtForUs?.();
            this.askedNextHand = false;
          }
          // First deal: seats are final now, pin everyone's display name.
          const model = this.callbacks.getModel();
          if (model.seatNames === null && model.members.length === 4) {
            dispatch({ _tag: "SeatNamesSet", ...this.seatPresentation(model.members) });
          }
          // Hand N's first bidder sits at server seat (N-1) mod 4; the
          // dealer shuffles and deals from their left. Our cards are shown
          // once our packet has landed. A rejoin's snapshot never comes here.
          const hold = this.callbacks.presentDeal(
            this.toView((this.callbacks.getModel().handNumber - 1) % 4),
            this.callbacks.getModel().hand.length === 0
          );
          if (hold > 0) yield* Effect.sleep(`${hold} millis`);
          dispatch({ _tag: "HandDealt", cards: event.cards });
          yield* Effect.sleep(`${this.callbacks.getPacing().dealCompleteMs} millis`);
          return false;
        }

        case "Turn":
          // After a complete trick, the next leader is the trick's winner.
          yield* this.finishTrickIfComplete(this.toView(event.playerIndex));
          dispatch({ _tag: "ActivePlayerChanged", playerIndex: this.toView(event.playerIndex) });
          return false;

        case "BidRequested":
          dispatch({ _tag: "PhaseChanged", phase: "bidding" });
          dispatch({
            _tag: "RequestReceived",
            request: { kind: "bid", minBid: event.minBid },
          });
          return false;

        case "BidPlaced":
          yield* this.presentThenPause(
            { _tag: "BidPlaced", playerIndex: this.toView(event.playerIndex), bid: event.bid },
            this.callbacks.getPacing().bidPauseMs
          );
          return false;

        case "BidResult":
          // The last to speak would stay lit as "bidding…" while the rest of the cards are dealt.
          dispatch({ _tag: "ActivePlayerChanged", playerIndex: null });
          dispatch({ _tag: "BidWon", playerIndex: this.toView(event.playerIndex), bid: event.bid });
          return false;

        case "ChooseTrumpRequested":
          // No turn comes with this, and the last bidder would stay lit as "bidding…".
          dispatch({ _tag: "ActivePlayerChanged", playerIndex: 0 });
          dispatch({ _tag: "RequestReceived", request: { kind: "trump" } });
          return false;

        case "TrumpSelected":
          dispatch({ _tag: "TrumpSet", suit: event.suit ?? this.chosenTrump, exposed: false });
          return false;

        case "TrumpExposed":
          dispatch({
            _tag: "TrumpRevealed",
            suit: event.suit,
            playerIndex: this.toView(event.playerIndex),
          });
          return false;

        case "CardPlayed": {
          this.cardsInTrick++;
          this.trickPoints += cardPoints(event.card);
          if (this.locallyPlayed.delete(event.card.id)) return false; // already rendered
          if (this.toView(event.playerIndex) === 0 && this.locallyPlayed.size > 0) {
            // ours was too late: the server had already picked another
            this.correctTable("Time's up — another card was played for you");
            return false;
          }
          yield* this.presentThenPause(
            { _tag: "CardPlayed", card: event.card, playerIndex: this.toView(event.playerIndex) },
            this.callbacks.getPacing().cardPauseMs
          );
          return false;
        }

        case "PlayRequested": {
          dispatch({ _tag: "PhaseChanged", phase: "playing" });
          if (event.trumpSuit !== null) {
            dispatch({ _tag: "TrumpSet", suit: event.trumpSuit, exposed: true });
          }
          const mustTrump = this.justExposed;
          this.justExposed = false;
          dispatch({
            _tag: "RequestReceived",
            request: { kind: "play", firstSuit: event.firstSuit, trumpSuit: event.trumpSuit, mustTrump },
          });
          // The cards before this turn took a while to land: our time starts from now that it shows.
          this.socket?.send({ _tag: "TurnSeen", email: this.email });
          return false;
        }

        case "PointsWon": {
          const points = [0, 1, 2, 3].map((view) => event.points.get(this.toServer(view)) ?? 0);
          // No turn broadcast follows the last trick — derive its winner from
          // the gap between the final totals and what we attributed so far.
          const lastWinner =
            this.trickPoints > 0
              ? (([0, 1, 2, 3] as const).find(
                  (view) => points[view] - this.pointsTaken[view] === this.trickPoints
                ) ?? null)
              : null;
          yield* this.finishTrickIfComplete(lastWinner);
          // only the hand is over — hand-result (and possibly match-over)
          // follow on the same socket, so the loop keeps running
          dispatch({ _tag: "HandFinished", points });
          return false;
        }

        case "HandResult": {
          // evens is the team of even *server* seats; ours iff we sit even
          const usEvens = this.myServerIndex % 2 === 0;
          dispatch({
            _tag: "HandResult",
            bidder: this.toView(event.bidder),
            bid: event.bid,
            made: event.made,
            us: usEvens ? event.evens : event.odds,
            them: usEvens ? event.odds : event.evens,
            target: event.target,
            delta: event.delta,
            handsWon: this.ourHandsWon(event.handsWon),
          });
          return false;
        }

        case "MatchOver": {
          rememberActiveMatch(null);
          this.inRoom = false;
          const usEvens = this.myServerIndex % 2 === 0;
          dispatch({
            _tag: "MatchOver",
            winner: (event.winner === "evens") === usEvens ? "us" : "them",
            us: usEvens ? event.evens : event.odds,
            them: usEvens ? event.odds : event.evens,
            hands: event.hands,
            handsWon: this.ourHandsWon(event.handsWon),
          });
          // Stay open so post-match Standings and inline name claims receive their reply.
          return false;
        }

        case "PlayerDisconnected":
          if (this.saidAway.includes(event.email)) {
            this.saidAway = this.saidAway.filter((member) => member !== event.email);
            return false;
          }
          // our own drop notice can only reach us after we reconnected
          if (event.email !== this.email) {
            this.callbacks.status(
              this.callbacks.getModel().phase === "lobby"
                ? `${this.nameOf(event.email)} is away. Their seat is kept for ${timeWords(event.graceSeconds)}.`
                : `${this.nameOf(event.email)} lost connection — holding their seat up to ${event.graceSeconds}s…`
            );
          }
          return false;

        case "PlayerReconnected":
          this.saidAway = [];
          if (event.email !== this.email) {
            this.callbacks.status(
              `${this.nameOf(event.email)} is back.`
            );
          }
          return false;

        // Never queued: see arrived().
        case "EmotePlayed":
        case "TurnTimer":
          return false;

        case "TimedOut": {
          const seat = this.toView(event.seat);
          if (seat === 0) {
            // the server's pick for us follows; whatever we were about to answer is off
            this.myDeadline = null;
            this.callbacks.dispatch({ _tag: "RequestCleared" });
          }
          this.callbacks.timedOut?.(seat);
          return false;
        }

        case "SeatAbandoned": {
          this.askForVote(event.email);
          return false;
        }

        case "SeatReplaced": {
          // the seat's new identity reaches everyone: refresh members and
          // the pinned seat names, then carry on playing
          const model = this.callbacks.getModel();
          dispatch({ _tag: "MembersChanged", members: event.members });
          if (model.seatNames !== null) {
            dispatch({ _tag: "SeatNamesSet", ...this.seatPresentation(event.members) });
          }
          const name = inSentence(memberDisplayName(event.email, event.members));
          // a person in the seat is its own player, back in time: the vote is off
          this.callbacks.status(isBot(event.email) ? `${name} takes over the seat.` : `${name} is back.`);
          this.callbacks.seatResolved();
          return false;
        }

        case "Leaderboard":
          this.callbacks.leaderboard?.(event.rows);
          return false;

        case "Standings":
          this.callbacks.standings(event.standings);
          return false;

        case "NoRunningGame":
          // the match we tried to rejoin is gone — back to a fresh start
          if (this.callbacks.getModel().phase === "finished") return false;
          rememberActiveMatch(null);
          this.callbacks.status(
            event.replaced ? "You were away too long, so a bot took your seat in that match." : "That match has ended."
          );
          dispatch({ _tag: "PhaseChanged", phase: "idle" });
          return true;

        case "GameSnapshot": {
          const s = event.snapshot;
          const correcting = this.correcting;
          this.correcting = null;
          this.asked = null;
          this.inRoom = true;
          this.askedNextHand = false;
          this.myServerIndex = s.yourSeat;
          this.cardsInTrick = s.trick.length;
          this.trickPoints = s.trick.reduce((sum, play) => sum + cardPoints(play.card), 0);
          this.pointsTaken = [0, 1, 2, 3].map(
            (view) => s.points.get(this.toServer(view)) ?? 0
          );
          this.locallyPlayed.clear();
          this.chosenTrump = null;
          this.justExposed = correcting?.mustTrump ?? false;
          this.playing();

          const phase =
            s.stage === "between-hands" ? "hand-finished"
            : s.stage === "choosing-trump" ? "choosing-trump"
            : s.stage === "playing" ? "playing"
            : "bidding";
          const seats = this.seatPresentation(s.members);
          const tricksByView = [0, 1, 2, 3].map(
            (view) => s.tricks.get(this.toServer(view)) ?? 0
          );
          const usEvens = s.yourSeat % 2 === 0;
          dispatch({
            _tag: "SnapshotRestored",
            model: {
              ...initialGameModel,
              phase,
              roomName: s.room,
              members: s.members,
              // the host created the room first, so they sit at the end of
              // the server's newest-first member list
              isHost: s.members[s.members.length - 1] === this.email,
              seatMembers: seats.members,
              seatNames: seats.names,
              hand: [...s.yourHand],
              playedCards: s.trick.map((play) => ({
                card: play.card,
                playerIndex: this.toView(play.seat),
              })),
              activePlayer: s.awaiting !== null ? this.toView(s.awaiting) : null,
              score: this.pointsTaken[0] + this.pointsTaken[2],
              tricks: tricksByView[0] + tricksByView[2],
              theirScore: this.pointsTaken[1] + this.pointsTaken[3],
              theirTricks: tricksByView[1] + tricksByView[3],
              currentBid: s.bidResult?.value ?? s.highBid?.value ?? 16,
              bidsPlaced: s.bidResult || s.highBid ? 1 : 0,
              highBidder: s.highBid ? this.toView(s.highBid.seat) : null,
              bidWinner: s.bidResult ? this.toView(s.bidResult.seat) : null,
              finalBid: s.bidResult?.value ?? null,
              trumpSuit: s.trumpSuit,
              trumpExposed: s.trumpExposed,
              matchUs: usEvens ? s.evens : s.odds,
              matchThem: usEvens ? s.odds : s.evens,
              matchTarget: s.target,
              handNumber: s.handNumber,
              handsWon: this.ourHandsWon(s.handsWon),
            },
          });
          this.callbacks.status(correcting ? "" : "Reconnected — back at the table.");
          // before the panels it counts down on
          if (s.nextHandIn !== undefined) this.startTurnClock(0, s.nextHandIn);
          // between hands, the verdict panel comes back up
          if (s.lastResult && phase === "hand-finished") {
            yield* this.handleEvent(s.lastResult);
          }
          // and if the server was waiting on us, the original request re-arms
          // the bid/trump/play UI exactly as if it had just arrived
          if (s.request) {
            yield* this.handleEvent(s.request);
          }
          this.myDeadline = null;
          if (s.awaiting !== null && s.turnEndsIn !== null) this.startTurnClock(s.awaiting, s.turnEndsIn);
          if (s.vote) this.askForVote(s.vote.email);
          if (correcting) this.callbacks.cardReturned?.(correcting.reason);
          return false;
        }

        case "ServerError": {
          const friendly: Record<string, string> = {
            "already-in-match": "You're still in a match — taking you back to it…",
            "user-not-connected": "The server lost track of you. Try again in a moment.",
            "no-such-room": "That table is no longer open.",
            "room-full": "That table is already full.",
            "must-open-bid": "You open the bidding — pick a bid of 16 or more.",
            "invalid-bid": "That bid is no longer high enough.",
            "invalid-card": "You must follow suit while you can.",
            "must-play-trump": "You called for the trump, so you must play one.",
            "invalid-expose": "You can only call for the trump when you cannot follow suit.",
          };
          const match = Object.keys(friendly).find((key) => event.message.includes(key));
          const { asked } = this;
          // our match is there but not up yet, and the server hangs up next: the way back asks again
          if (event.message.includes("match-not-ready")) return false;
          // a match we have just left can hold us a moment longer
          if (
            (match === "already-in-match" || match === "user-not-connected") &&
            !this.inRoom && asked && asked.kind !== "rejoin" && leftMatch()
          ) {
            return yield* this.askAgainSoon(asked);
          }
          this.callbacks.status(match ? friendly[match] : `Server rejected that: ${event.message}`);
          // the server refused to seat us elsewhere while our match still
          // runs — go claim that seat instead of arguing
          if (match === "already-in-match") {
            this.searching = false;
            this.asked = { kind: "rejoin" };
            this.socket?.send({ _tag: "Rejoin", email: this.email });
            return false;
          }
          // it has forgotten the player it had at this table: coming back puts that right
          if (match === "user-not-connected" && this.inRoom) {
            this.socket?.sever();
            return false;
          }
          // the card we have already laid on the table isn't there: back to what the server has
          if ((match === "invalid-card" || match === "must-play-trump") && this.locallyPlayed.size > 0) {
            this.correctTable(friendly[match], match === "must-play-trump");
            return false;
          }
          // a second find-match while the first still stands: we are searching already
          if (event.message.includes("already-searching")) {
            this.callbacks.status("");
            return false;
          }
          // a search the server refused leaves us at the start screen, with its reason up
          if (match === "user-not-connected" && this.searching) {
            this.searching = false;
            dispatch({ _tag: "SearchEnded" });
            return false;
          }
          // a failed entry (vanished or full table — e.g. a stale invite
          // link) must hand back a working start screen, not a bare felt
          if (!this.inRoom && (match === "no-such-room" || match === "room-full")) {
            const refused = this.joinedRoomName;
            this.joinedRoomName = null;
            rememberLobby(null);
            const ownTable = asked?.kind === "join" && asked.back && refused?.includes(`#${persistentTableTag()}`);
            if (ownTable) this.callbacks.status("Your table closed while you were away. Open a new one to play.");
            dispatch({ _tag: "PhaseChanged", phase: "idle" });
            if (refused !== null && !ownTable) this.callbacks.joinRefused?.(refused);
            return true;
          }
          return false;
        }

        case "Broken":
          return yield* Effect.die(event.error);

        case "Disconnected":
          if (this.callbacks.getModel().phase === "finished") {
            return true;
          }
          if (this.inRoom || this.searching || this.asked) {
            this.callbacks.status("Disconnected from the game server.");
          }
          dispatch({ _tag: "PhaseChanged", phase: "idle" });
          return true;

        default:
          return false;
      }
    });
  }
}
