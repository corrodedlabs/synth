import { Effect, Fiber, Queue } from "effect";
import {
  cardPoints,
  decodeServerEvent,
  encodeCommand,
  ServerEvent,
  StandingsData,
  StandingsWindow,
  TableState,
} from "../net/protocol";
import { persistentPlayerKey } from "../net/playerKey";
import { connectSocket, GameSocket, SocketError } from "../net/SocketService";
import { memberDisplayName } from "../ui/PlayerProfile";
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
  // a card is due from this view seat by deadline (Date.now() milliseconds); null when nobody is on the clock
  readonly turnTimer?: (seat: PlayerIndex, deadline: number | null) => void;
  // the server played a card for this view seat: their time ran out
  readonly timedOut?: (seat: PlayerIndex) => void;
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
}

// What the session should do once the socket is up.
export type SessionIntent = "create-room" | "find-match" | "rejoin" | "join" | "standings";

// Identity persists across refreshes so a reconnecting page presents the
// same email and gets its seat back; the active-match key tells the next
// page load that there is a match worth rejoining.
const PLAYER_ID_KEY = "game28-player-id";
const PLAYER_NAME_KEY = "game28-player-name";
const TABLE_TAG_KEY = "game28-table-tag";
const ACTIVE_MATCH_KEY = "game28-active-match";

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

// the player gives up on an interrupted match (the reconnect screen's
// abandon button): the seat is left to expire in its server-side grace
export function forgetActiveMatch() {
  rememberActiveMatch(null);
}

// Server endpoint resolution, most specific wins:
// ?server=ws://… → ?port=9000 (localhost) → VITE_SERVER_URL (production build)
// → ws://localhost:8081/test (dev default).
function serverUrl(): string {
  const params = new URLSearchParams(window.location.search);
  const explicit = params.get("server");
  if (explicit) return explicit;
  const port = params.get("port");
  if (port) return `ws://localhost:${port}/test`;
  const configured = import.meta.env.VITE_SERVER_URL as string | undefined;
  if (configured) return configured;
  return "ws://localhost:8081/test";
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
      if (event?._tag === "RoomStatus" && event.roomName === roomName) {
        finish({ state: event.state, seated: event.seated });
      }
    };
    socket.onerror = () => finish(null);
    socket.onclose = () => finish(null);
  });
}

// App-level liveness ping so hosting proxies (fly.io, Netlify previews) don't
// cull a quiet lobby socket.
const PING_INTERVAL = "25 seconds";

// How long the server has to answer a ping before the connection counts as dead.
const PONG_WAIT = "10 seconds";

// A card sent this close to the deadline could cross the one the server plays for us.
const TURN_MARGIN_MS = 400;

const MAX_PLAYERS = 4;

// A little over the server's gap between one player's emotes. Two taps this far apart can still reach it
// closer together on a bad connection, and it would drop the second after we had already shown it.
const EMOTE_GAP_MS = 300;

export class GameSession {
  private socket: GameSocket | null = null;
  private fiber: Fiber.RuntimeFiber<void, SocketError> | null = null;
  private myServerIndex = 0;
  private inRoom = false;
  // Play online: the server has us in its pool, and has not seated us yet
  private searching = false;
  private currentIntent: SessionIntent = "create-room";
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
  readonly displayName: string;
  readonly roomName: string;
  // game points the table we create will play to (quick 2 / classic 6)
  tableTarget = 6;
  standingsWindow: StandingsWindow = "week";

  constructor(private callbacks: SessionCallbacks, playerName: string, rejoinEmail?: string) {
    const id = persistentPlayerId();
    const slug =
      playerName.trim().toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "") ||
      "player";
    this.displayName = playerName.trim() || "Player";
    // a rejoining page must present exactly the email that holds the seat
    this.email = rejoinEmail ?? `${slug}-${id}@game.local`;
    this.roomName = `${this.displayName}'s table #${persistentTableTag()}`;
    const clean = playerName.trim();
    if (clean && clean.toLowerCase() !== "player") {
      try {
        localStorage.setItem(PLAYER_NAME_KEY, clean);
      } catch {
        // fine — the name just won't be prefilled next time
      }
    }
  }

  start(intent: SessionIntent, joinRoom?: string) {
    this.fiber = Effect.runFork(
      this.program(intent, joinRoom).pipe(
        Effect.catchAll((error) =>
          Effect.sync(() => {
            this.callbacks.status(error.message);
            this.callbacks.dispatch({ _tag: "PhaseChanged", phase: "idle" });
          })
        )
      )
    );
  }

  destroy() {
    if (this.fiber) {
      Effect.runFork(Fiber.interrupt(this.fiber));
      this.fiber = null;
    }
    this.socket?.close();
    this.socket = null;
  }

  // The name this session plays under is fixed when it connects. Sitting down
  // under a new one takes a new connection, which is only safe away from a table.
  canRename(): boolean {
    return !this.inRoom;
  }

  // --- lobby input (called from the UI) ---

  createRoom() {
    if (!this.socket || this.inRoom) return;
    this.socket.send({
      _tag: "MakeRoom",
      hostEmail: this.email,
      roomName: this.roomName,
      target: this.tableTarget,
    });
  }

  // Play online: the server forms the group and says how it is going.
  findMatch() {
    if (!this.socket || this.inRoom || this.searching) return;
    this.searching = true;
    this.callbacks.status("");
    this.callbacks.dispatch({ _tag: "SearchStarted" });
    this.socket.send({ _tag: "FindMatch", email: this.email });
  }

  // Back to the start screen at once. Should the group have formed before the
  // server reads this, the room-members that follows still seats us: the
  // server's word on where we are wins.
  cancelSearch() {
    if (!this.socket || !this.searching) return;
    this.searching = false;
    this.socket.send({ _tag: "CancelSearch", email: this.email });
    this.callbacks.dispatch({ _tag: "SearchEnded" });
  }

  // Stop waiting: whoever is in the group plays, with bots in the empty seats.
  playBotsNow() {
    if (!this.socket || !this.searching) return;
    this.socket.send({ _tag: "PlayBotsNow", email: this.email });
  }

  join(roomName: string) {
    if (!this.socket || this.inRoom) return;
    this.joinedRoomName = roomName;
    this.socket.send({ _tag: "JoinRoom", roomName, email: this.email });
    this.callbacks.status("Joining the table…");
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

  addBot(seat?: number) {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.members.length >= MAX_PLAYERS) return;
    this.socket.send({ _tag: "AddBot", roomName: this.roomName, seat });
  }

  startGame() {
    const model = this.callbacks.getModel();
    if (!this.socket || !model.isHost || model.members.length !== MAX_PLAYERS) return;
    this.socket.send({ _tag: "StartGame", roomName: this.roomName });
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
    this.socket.send({ _tag: "NextHand", email: this.email });
  }

  requestLeaderboard() {
    this.socket?.send({ _tag: "GetLeaderboard" });
  }

  requestStandings(window: StandingsWindow = this.standingsWindow) {
    this.standingsWindow = window;
    this.socket?.send({ _tag: "GetStandings", email: this.email, window });
  }

  // Persist a claimed display name locally and register it with the server's
  // standings table under the same persistent player id.
  claimName(playerName: string) {
    const clean = playerName.trim();
    const low = clean.toLowerCase();
    if (!clean || low === "player" || low === "guest") return;
    try {
      localStorage.setItem(PLAYER_NAME_KEY, clean);
    } catch {
      // ignore storage failure
    }
    const id = persistentPlayerId();
    const slug =
      clean.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "") || "player";
    this.socket?.send({ _tag: "GetStandings", email: `${slug}-${id}@game.local`, window: this.standingsWindow });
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

  // Walking out on purpose: the server aborts the match for everyone at
  // once instead of granting our seat a reconnect grace window.
  leaveGame() {
    rememberActiveMatch(null);
    this.socket?.send({ _tag: "LeaveGame", email: this.email });
  }

  // Test bridge: sever the websocket the way a backgrounded phone's OS
  // does — the close event still fires (unlike destroy()), so the session
  // walks the real disconnected → reconnect-screen → retry path.
  dropConnection() {
    this.socket?.drop();
  }

  // A tab returning to the foreground pings at once: if the OS killed the
  // connection while we slept, the send surfaces the close event now
  // instead of leaving a half-open socket lingering until the heartbeat.
  nudge() {
    if (this.socket?.isOpen()) this.socket.send({ _tag: "Ping" });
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

  private startTurnClock(seatOnServer: number, deadline: number) {
    const seat = this.toView(seatOnServer);
    this.myDeadline = seat === 0 ? deadline : null;
    this.callbacks.turnTimer?.(seat, deadline);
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
    this.inRoom = false;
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

  private program(intent: SessionIntent, joinRoom?: string): Effect.Effect<void, SocketError> {
    this.currentIntent = intent;
    return Effect.gen(this, function* () {
      const { dispatch } = this.callbacks;
      dispatch({ _tag: "PhaseChanged", phase: "connecting" });
      this.callbacks.status("Connecting…");

      // The session holds each event for the table's pacing. An emote is a live reaction rather than part
      // of the game, so it never waits in that line.
      const socket = yield* connectSocket(serverUrl(), (event) => {
        if (event._tag === "TurnTimer") {
          this.startTurnClock(event.seat, Date.now() + event.seconds * 1000);
          return true;
        }
        if (event._tag !== "EmotePlayed") return false;
        this.showEmote(event.seat, event.emote);
        return true;
      });
      this.socket = socket;

      socket.send({ _tag: "ClientHello", platform: "web", version: 1 });
      socket.send({ _tag: "ConnectUser", email: this.email, picUrl: "none", key: persistentPlayerKey() });
      // connect-user is acked with an unparseable #<void>; give the server a
      // beat so the user exists before the room is created.
      yield* Effect.sleep("300 millis");

      // heartbeat — dies with this fiber when the session ends. The server answers every ping, so a
      // connection that stays silent after one is dead: a phone's network can drop it without a word, and
      // waiting for the browser to notice leaves the table frozen for a minute or more.
      yield* Effect.fork(
        Effect.forever(
          Effect.gen(this, function* () {
            yield* Effect.sleep(PING_INTERVAL);
            if (this.callbacks.getModel().phase === "finished") return;
            const sent = Date.now();
            socket.send({ _tag: "Ping" });
            yield* Effect.sleep(PONG_WAIT);
            if (this.callbacks.getModel().phase === "finished") return;
            if (socket.isOpen() && socket.lastHeard() < sent) {
              console.warn("[ws] no answer to a ping: the connection is dead, reconnecting");
              socket.sever();
            }
          })
        )
      );

      if (intent === "create-room") {
        this.createRoom();
      } else if (intent === "rejoin") {
        this.callbacks.status("Rejoining your match…");
        socket.send({ _tag: "Rejoin", email: this.email });
      } else if (intent === "join" && joinRoom) {
        // an invite link: go straight to that table
        this.join(joinRoom);
      } else if (intent === "standings") {
        this.callbacks.status("");
        this.requestStandings(this.standingsWindow);
      } else if (intent === "find-match") {
        this.findMatch();
      }

      for (;;) {
        const event = yield* Queue.take(socket.events);
        const finished = yield* this.handleEvent(event);
        if (finished) return;
      }
    });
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

  // Server events can arrive back-to-back, especially when bots answer
  // immediately. Present one event and hold the queue long enough for the
  // player to perceive it before the next event is rendered.
  private presentThenPause(action: GameAction, durationMs: number): Effect.Effect<void> {
    return Effect.gen(this, function* () {
      this.callbacks.dispatch(action);
      yield* Effect.sleep(`${durationMs} millis`);
    });
  }

  private handleEvent(event: ServerEvent): Effect.Effect<boolean> {
    const { dispatch } = this.callbacks;
    return Effect.gen(this, function* () {
      switch (event._tag) {
        case "RoomCreated":
          this.inRoom = true;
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
              names: event.names,
              members: event.members,
              secondsLeft: event.secondsLeft,
            });
          }
          return false;

        case "SearchCancelled":
          // ours was already answered on the spot; this covers a server that ends it
          if (this.searching) {
            this.searching = false;
            dispatch({ _tag: "SearchEnded" });
          }
          return false;

        case "RoomMembers": {
          this.myServerIndex = event.members.indexOf(this.email);
          if (this.inRoom) {
            dispatch({ _tag: "MembersChanged", members: event.members, target: event.target, seats: event.seats });
          } else if (this.myServerIndex >= 0) {
            // our join went through, or Play online found our group: this
            // broadcast is our welcome, and the deal follows
            // (a table we asked to join has its name; only Play online seats us unasked)
            const online = this.joinedRoomName === null;
            this.searching = false;
            this.inRoom = true;
            dispatch({
              _tag: "RoomEntered",
              roomName: this.joinedRoomName ?? (online ? "Online match" : "table"),
              members: event.members,
              isHost: false,
              target: event.target,
              online,
            });
            if (event.seats) dispatch({ _tag: "MembersChanged", members: event.members, seats: event.seats });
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
          if (this.inRoom) this.exitRoom("A player disconnected — the game was abandoned.");
          return false;

        case "StartGameFailed":
          this.callbacks.status(
            event.reason === "room-not-ready"
              ? "The table needs 4 players before the game can start."
              : "This game has already started."
          );
          return false;

        case "HandDealt": {
          // mark the match rejoinable for a future page load
          rememberActiveMatch(this.email);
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
            dispatch({ _tag: "HandReset" });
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
          dispatch({ _tag: "BidWon", playerIndex: this.toView(event.playerIndex), bid: event.bid });
          return false;

        case "ChooseTrumpRequested":
          // No turn comes with this, and the last bidder would stay lit as "bidding…".
          dispatch({ _tag: "ActivePlayerChanged", playerIndex: 0 });
          dispatch({ _tag: "RequestReceived", request: { kind: "trump" } });
          return false;

        case "TrumpSelected":
          dispatch({ _tag: "TrumpSet", suit: this.chosenTrump, exposed: false });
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
          });
          // Stay open so post-match Standings and inline name claims receive their reply.
          return false;
        }

        case "PlayerDisconnected":
          // our own drop notice can only reach us after we reconnected
          if (event.email !== this.email) {
            this.callbacks.status(
              `${memberDisplayName(event.email, this.callbacks.getModel().members)} lost connection — holding their seat ` +
                `up to ${event.graceSeconds}s…`
            );
          }
          return false;

        case "PlayerReconnected":
          if (event.email !== this.email) {
            this.callbacks.status(
              `${memberDisplayName(event.email, this.callbacks.getModel().members)} is back.`
            );
          }
          return false;

        // Never queued: see connectSocket in program.
        case "EmotePlayed":
        case "TurnTimer":
          return false;

        case "TimedOut": {
          const seat = this.toView(event.seat);
          if (seat === 0) {
            // the server's pick for us follows; whatever we were about to play is off
            this.myDeadline = null;
            this.callbacks.dispatch({ _tag: "RequestCleared" });
          }
          this.callbacks.timedOut?.(seat);
          return false;
        }

        case "SeatAbandoned": {
          const name = memberDisplayName(event.email);
          this.callbacks.status(`${name} abandoned the match.`);
          this.callbacks.seatAbandoned(name);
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
          this.callbacks.status(
            `${memberDisplayName(event.email, event.members)} takes over the seat.`
          );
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
          rememberActiveMatch(null);
          this.callbacks.status("That match has ended.");
          dispatch({ _tag: "PhaseChanged", phase: "idle" });
          return true;

        case "GameSnapshot": {
          const s = event.snapshot;
          this.inRoom = true;
          this.myServerIndex = s.yourSeat;
          this.cardsInTrick = s.trick.length;
          this.trickPoints = s.trick.reduce((sum, play) => sum + cardPoints(play.card), 0);
          this.pointsTaken = [0, 1, 2, 3].map(
            (view) => s.points.get(this.toServer(view)) ?? 0
          );
          this.locallyPlayed.clear();
          this.chosenTrump = null;
          this.justExposed = false;
          rememberActiveMatch(this.email);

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
            },
          });
          this.callbacks.status("Reconnected — back at the table.");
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
          if (s.awaiting !== null && s.turnEndsIn !== null) {
            this.startTurnClock(s.awaiting, Date.now() + s.turnEndsIn * 1000);
          }
          return false;
        }

        case "ServerError": {
          const friendly: Record<string, string> = {
            "already-in-match": "You're still in a match — taking you back to it…",
            "user-not-connected": "The server lost track of you. Try again in a moment.",
            "wrong-player-key": "This device couldn't be matched to your player, so you'll start as a new one. Try again.",
            "too-many-players": "Too many new players from your network just now. Try again in a few minutes.",
            "no-such-room": "That table is no longer open.",
            "room-full": "That table is already full.",
            "must-open-bid": "You open the bidding — pick a bid of 16 or more.",
            "invalid-bid": "That bid is no longer high enough.",
            "invalid-card": "You must follow suit while you can.",
            "must-play-trump": "You called for the trump, so you must play one.",
            "invalid-expose": "You can only call for the trump when you cannot follow suit.",
          };
          const match = Object.keys(friendly).find((key) => event.message.includes(key));
          this.callbacks.status(match ? friendly[match] : `Server rejected that: ${event.message}`);
          // the server refused to seat us elsewhere while our match still
          // runs — go claim that seat instead of arguing
          if (match === "already-in-match") {
            this.searching = false;
            this.socket?.send({ _tag: "Rejoin", email: this.email });
            return false;
          }
          if (match === "wrong-player-key") {
            forgetPlayerId();
            dispatch({ _tag: "PhaseChanged", phase: "idle" });
            return true;
          }
          if (match === "too-many-players") {
            dispatch({ _tag: "PhaseChanged", phase: "idle" });
            return true;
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
            dispatch({ _tag: "PhaseChanged", phase: "idle" });
            if (refused !== null) this.callbacks.joinRefused?.(refused);
            return true;
          }
          return false;
        }

        case "Disconnected":
          if (this.callbacks.getModel().phase === "finished") {
            return true;
          }
          if (this.inRoom || this.searching || this.currentIntent !== "standings") {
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
