import "./telemetry";
import { SceneManager } from "./scene/SceneManager";
import { GameState } from "./game/GameState";
import { storedActiveMatch, storedPlayerName } from "./game/GameSession";
import { lobbyToReopen, releasePlaying } from "./game/seatMemory";
import { inviteLink } from "./ui/UiOverlay";

const container = document.getElementById("app")!;
const sceneManager = new SceneManager(container);
const gameState = new GameState(sceneManager);

const params = new URLSearchParams(window.location.search);

// Shadow/lighting tuning panel, loaded only when explicitly requested
if (params.has("debug")) {
  void import("./debug/DebugUI").then(({ DebugUI }) => {
    new DebugUI(
      gameState.getLighting(),
      gameState.getTable(),
      gameState.getHand()
    );
  });
}

// returning players get their name prefilled
const playerNameInput = document.getElementById('player-name') as HTMLInputElement | null;
const rememberedName = storedPlayerName();
if (playerNameInput && rememberedName) playerNameInput.value = rememberedName;

const interrupted = storedActiveMatch();
const joinTarget = params.get('join');
// a friends' table we were waiting at; a link to another one is the player's newer choice
const waitingAt = lobbyToReopen();
// an invite link arms every start screen this load may show — including
// the fallback one after a failed rejoin of an interrupted match
if (joinTarget) gameState.setJoinTarget(joinTarget);
if (params.has('mock')) {
  gameState.startMock();
} else if (interrupted) {
  // the previous page load was mid-match: reconnect straight into it
  // (the server answers no-running-game if it has since ended)
  gameState.rejoinMatch(interrupted.name, interrupted.email);
} else if (waitingAt && (!joinTarget || joinTarget === waitingAt.room)) {
  gameState.returnToTable(rememberedName ?? 'Player', waitingAt.email, waitingAt.room);
} else if (joinTarget) {
  // an invite link: the start screen leads with "Join <table>"
  gameState.prepareJoinLink(joinTarget);
} else {
  gameState.showStartScreen();
}

// Taps on the start screen made before this code loaded (see index.html) happen now, in order.
const early = window as unknown as { __earlyTaps?: HTMLButtonElement[] | null };
const earlyTaps = early.__earlyTaps ?? [];
early.__earlyTaps = null;
for (const button of earlyTaps) button.click();

// A phone returning from the background, or a network that is back: find out at once whether the connection
// survived, instead of showing a frozen table until the next heartbeat.
document.addEventListener('visibilitychange', () => {
  if (document.visibilityState === 'visible') gameState.wake();
});
window.addEventListener('online', () => gameState.wake());
window.addEventListener('pagehide', releasePlaying);

// Debug/automation bridge — lets tests drive the game without 3D drag gestures.
(window as unknown as { __game: unknown }).__game = {
  state: () => gameState.getModel(),
  legalCards: () => gameState.legalCardIds(),
  play: (cardId: string) => gameState.playCardById(cardId),
  cardScreenPos: (cardId: string) => gameState.cardScreenPosition(cardId),
  cardTapPoint: (cardId: string) => gameState.cardTapPoint(cardId),
  playedCardBounds: () => gameState.playedCardScreenBounds(),
  handCardBounds: () => gameState.handCardScreenBounds(),
  // the dealer's face-down deck and packets in flight (empty when none)
  dealerDeckBounds: () => gameState.dealerDeckScreenBounds(),
  cardOutlines: () => gameState.cardOutlines(),
  tableMessage: (title: string, detail: string) => gameState.showTableMessage(title, detail),
  bid: (value: number) => gameState.getSession()?.submitBid(value),
  pass: () => gameState.getSession()?.submitBid('pass'),
  trump: (suit: 'hearts' | 'diamonds' | 'clubs' | 'spades') => gameState.getSession()?.chooseTrump(suit),
  expose: () => gameState.getSession()?.exposeTrump(),
  nextHand: () => gameState.getSession()?.nextHand(),
  // lobby controls
  createTable: (name: string, target?: number) => gameState.createTable(name ?? 'tester', target ?? 6),
  // Play online: search, stop waiting and fill with bots, or give up
  playOnline: (name: string) => gameState.playOnline(name ?? 'tester'),
  playBotsNow: () => gameState.getSession()?.playBotsNow(),
  cancelSearch: () => gameState.getSession()?.cancelSearch(),
  joinTable: (roomName: string) => gameState.getSession()?.join(roomName),
  addBot: () => gameState.getSession()?.addBot(),
  startGame: () => gameState.getSession()?.startGame(),
  leaveTable: () => gameState.getSession()?.leaveRoom(),
  leaveMatch: () => gameState.leaveMatch(),
  kick: (member: string) => gameState.getSession()?.kick(member),
  roomName: () => gameState.getSession()?.roomName,
  sounds: () => gameState.soundState(),
  cardStates: () => gameState.handCardStates(),
  arrangement: () => gameState.arrangementState(),
  arrange: (mode: "suit" | "strength" | "trump" | "deal" | "custom") =>
    gameState.arrangeCards(mode),
  doneArranging: () => gameState.finishArranging(),
  emote: (id: string) => gameState.getSession()?.sendEmote(id),
  resolveAbandon: (choice: 'replace' | 'close') => gameState.getSession()?.resolveAbandon(choice),
  standings: (name: string, window?: "week" | "all") => gameState.showStandings(name ?? 'viewer', window),
  // a new name on the connection we have; the page itself offers it on the start screen and after a match
  rename: (name: string) => gameState.getSession()?.rename(name),
  joinByLink: (name: string, roomName: string) => gameState.joinTable(name, roomName),
  // sever the websocket as a backgrounded phone's OS would (tests the
  // disconnected → reconnecting-screen → auto-rejoin path)
  dropSocket: () => gameState.getSession()?.dropConnection(),
  inviteLink: () => {
    const room = gameState.getModel().roomName;
    return room ? inviteLink(room) : null;
  },
};

// The start screen is opaque and covers the whole table, so while it is up the
// table isn't drawn: on a phone that drawing kept the page busy for seconds.
const startScreen = document.getElementById('start-screen');

function animate() {
  requestAnimationFrame(animate);
  if (startScreen && !startScreen.classList.contains('hidden')) return;
  gameState.update();
}

animate();
