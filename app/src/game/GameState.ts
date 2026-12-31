import { Effect, Fiber } from "effect";
import * as TWEEN from "@tweenjs/tween.js";
import { DragControls } from "../interaction/DragControls";
import { SceneManager } from "../scene/SceneManager";
import { Lighting } from "../scene/Lighting";
import { Table } from "../scene/Table";
import { SoundService } from "../utils/Sound";
import { ZenCardTextures } from "../utils/ZenCardTextures";
import { GameFeel } from "../ui/GameFeel";
import {
  bidderDelta,
  countHumanMembers,
  handResultCopy,
  isMatchDecided,
  matchGoalNote,
  matchPointsEarned,
  matchWinBonus,
  scoreText,
} from "../ui/HudModel";
import { Announcer } from "../ui/Announcer";
import { HandButtons } from "../ui/HandButtons";
import { fitNames } from "../ui/fitName";
import { PlayersScreen } from "../ui/PlayersScreen";
import { inSentence } from "../ui/nameText";
import { playerProfile } from "../ui/PlayerProfile";
import { contractWords, handCardName, newsOf, tableWords, whyNot } from "../ui/spoken";
import { ScoreHud, suitGlyph } from "../ui/ScoreHud";
import type { HudTrump } from "../ui/ScoreHud";
import { CHOOSE_TRUMP, createPlayerIdentity, SEAT_NAMES, trumpRevealCaption, UiOverlay, whatsAppInvite, YOUR_BID } from "../ui/UiOverlay";
import { Card } from "./Card";
import { DealerDeck } from "./DealerDeck";
import { arrangedCardIds } from "./CardArrangement";
import type { ArrangementMode, ArrangementPreset } from "./CardArrangement";
import {
  GameAction,
  GameModel,
  CardModel,
  PlayerIndex,
  Suit,
  actingHostEmail,
  canExposeTrump,
  gameReducer,
  initialGameModel,
  isLegalPlay,
  unplayableReason,
} from "./GameModel";
import { abandonStoredMatch, checkTable, GameSession, storedActiveMatch, storedPlayerName } from "./GameSession";
import type { SessionPlace } from "./GameSession";
import { ARRANGEMENT_KEY, playingInAnotherTab, rememberLobby, storedLobby } from "./seatMemory";
import type { StandingsWindow } from "../net/protocol";
import { Hand } from "./Hand";
import { mockGameProgram } from "./MockGameProgram";
import { GamePacing } from "./GamePacing";
import type { GamePacingProfile } from "./GamePacing";
import { PlayArea } from "./PlayArea";
import { isShortLandscape, objectScreenBounds, objectScreenHull, responsiveTableLayout, screenPointOnPlane } from "./TableLayout";
import type { OpponentSeat, ResponsiveTableLayout, ScreenPoint } from "./TableLayout";

// The last seconds of our turn show beside "Your turn"; before then the clock stays out of the way.
const TURN_CLOCK_SECONDS = 10;
// px the reveal button takes above a raised card in a short window: 44 of its own and its lower edge's 3, with 8 above and below.
const REVEAL_BAND = 63;

// How soon to try again after losing the connection: a drop is often over in a moment, and then it isn't.
const FIRST_RETURN_MS = 1_000;
const RETURN_MS = 3_000;

// An error that keeps coming back must not have us starting over for ever.
const MAX_REPAIRS = 3;
const REPAIR_WINDOW_MS = 5 * 60_000;

// The start screen's own connection: how long before it is tried again.
const WATCH_AGAIN_MS = 30_000;
// what changes who sits at our table, or whether we have one
const TABLE_ACTIONS: ReadonlySet<GameAction["_tag"]> = new Set<GameAction["_tag"]>([
  "RoomEntered", "RoomLeft", "MembersChanged", "NamesChanged", "SeatNamesSet", "HandDealt", "SearchStarted", "SearchEnded",
  "PhaseChanged",
]);

// The browser usually gives a lost picture back within a second or two.
const PICTURE_WAIT_MS = 4_000;

export class GameState {
  private sceneManager: SceneManager;
  // when our bid, trump or card is due (Date.now() milliseconds), and the tick that shows the last seconds of it
  private turnDeadline: number | null = null;
  private turnClockTick: number | null = null;
  // our time ran out, and the bid, trump or card the server picks for us is on its way
  private playedForUs = false;
  // the next try at getting back to a match or a waiting table, and how many there have been
  private returnTimer: number | null = null;
  private returnTries = 0;
  private repairs: number[] = []; // when we last started over after an error
  private pictureTimer: number | null = null;
  // the player opened Standings and hasn't closed them: replies go on screen
  private standingsOpen = false;
  private lighting: Lighting;
  private table: Table;
  private hand: Hand;
  private playArea: PlayArea;
  private dealerDeck: DealerDeck;
  private pacing = new GamePacing();
  private zenTextures: ZenCardTextures;
  private dragControls: DragControls;
  private tableLayout: ResponsiveTableLayout = responsiveTableLayout(
    window.innerWidth,
    window.innerHeight
  );
  private turnLine = "";
  // Takes a trick's outcome away before its cards move.
  private outcomeTimer: number | null = null;
  private ui: UiOverlay;
  private sound = new SoundService();
  private session: GameSession | null = null;
  private model: GameModel = initialGameModel;
  private mockFiber: Fiber.RuntimeFiber<void, never> | null = null;
  private mockMode = false;
  private trumpRevealAnnounced = false;
  private arrangementAvailable = false;
  private arranging = false;
  private arrangementMode: ArrangementMode = "deal";
  private dealOrderIds: string[] = [];

  private scoreElement: HTMLElement | null = null;
  private tricksElement: HTMLElement | null = null;
  private matchElement: HTMLElement | null = null;
  private feel: GameFeel;
  private hud = new ScoreHud();
  // What the HUD is showing, which can lag the model while something flies to it.
  private shownPoints = { us: 0, them: 0 };
  private shownMatch = { us: 0, them: 0 };
  private heldMatch: { us: number; them: number } | null = null;
  private heldTrump: HudTrump | null = null;
  // Trump has been chosen this hand, whether or not we know what it is.
  private trumpPlaced = false;
  private hudValues = { score: 0, theirScore: 0, tricks: 0, theirTricks: 0, matchUs: 0, matchThem: 0 };
  private scoreTween: TWEEN.Tween<typeof this.hudValues> | null = null;
  private raiseHintShown = false;
  private lastMatchEarnedPts = 0;
  private decidedFallbackTimer: number | null = null;
  private announcer = new Announcer(
    document.getElementById("spoken-log") as HTMLElement,
    document.getElementById("spoken-now") as HTMLElement
  );
  private handButtons: HandButtons;
  private clockSaid = false; // for this turn
  private players: PlayersScreen;
  private bringBots = false; // the table starts as soon as they are seated
  private nextWatch = 0; // when to connect again for the start screen (Date.now())

  constructor(sceneManager: SceneManager) {
    this.sceneManager = sceneManager;

    this.lighting = new Lighting(this.sceneManager.scene);
    this.table = new Table(this.sceneManager.scene);
    this.hand = new Hand(this.sceneManager.scene, this.sceneManager.camera);
    this.handButtons = new HandButtons(document.getElementById("hand-cards") as HTMLElement, {
      press: (id) => this.pressCard(id),
      move: (id, by) => this.moveCardBy(id, by),
      focused: (id) => this.hand.setFocused(id, this.pacing.profile().reducedMotion),
      say: (text) => this.say(text),
    });
    this.hand.setOnChange(() => this.renderHandButtons());
    this.playArea = new PlayArea(this.sceneManager.scene, this.sceneManager.camera);
    this.playArea.setPacing(this.pacing.profile());
    this.playArea.setOnCardLand(() => this.sound.cardLand());
    this.zenTextures = new ZenCardTextures();
    this.dealerDeck = new DealerDeck(
      this.sceneManager.scene,
      this.sceneManager.camera
    );
    this.dealerDeck.setKeepOut(() => this.textKeepOut());
    void this.zenTextures.waitForLoad().then(
      () => this.dealerDeck.setBackTexture(this.zenTextures.getFramedBackTexture()),
      () => this.dealerDeck.setBackTexture(this.zenTextures.getFramedBackTexture())
    );
    this.feel = new GameFeel(this.sound, () => this.pacing.profile());

    this.dragControls = new DragControls(
      this.sceneManager.camera,
      this.sceneManager.domElement,
      this.hand,
      {
        mode: () =>
          this.arranging
            ? "arrange"
            : this.mockMode || this.model.pendingRequest?.kind === "play"
              ? "play"
              : "inactive",
        canPlay: (card) => this.cardIsPlayable(card),
        tryPlay: (card) => this.tryPlayCard(card),
        arrangementChanged: () => this.saveArrangement(),
        onUnplayableTap: () => {
          const why = unplayableReason(this.model);
          if (why) this.ui.showPlayHint(why);
        },
        onCardRaised: () => {
          if (!this.raiseHintShown && this.model.handNumber <= 1 && this.model.tricks + this.model.theirTricks === 0) {
            this.raiseHintShown = true;
            this.ui.showPlayHint("Tap again to play", 2000);
          }
        },
      }
    );

    this.players = new PlayersScreen({
      send: (command) => this.session?.sendAboutPlayers(command) ?? false,
      requireName: () => this.model.phase === "lobby" || this.ui.requirePlayerName(),
      connect: () => void this.sessionFor(this.ui.currentPlayerName() || this.session?.displayName || "Player"),
      openTable: () => {
        if (!this.tableCanShow(() => this.players.open())) return;
        const session = this.sessionFor(this.ui.currentPlayerName());
        if (!session.canSitDown()) return;
        session.tableTarget = 2;
        session.createRoom();
      },
      leaveTable: () => this.session?.leaveRoom(),
      joinTable: (roomName) => this.sitWith(roomName),
      startWithBots: () => this.startWithBots(),
      makePartner: (member) => this.session?.makePartner(member),
      kick: (member) => this.session?.kick(member),
      shareTable: (roomName) => void window.open(whatsAppInvite(roomName), "_blank", "noopener"),
      nextTable: () => this.session?.roomName ?? "",
      chime: () => this.sound.yourTurn(),
      say: (text) => this.say(text),
    });
    this.ui = new UiOverlay({
      onEscape: () => {
        if (this.players.declineCard()) return true;
        if (!this.players.isOpen()) return false;
        this.players.goBack();
        return true;
      },
      onHome: () => {
        this.players.home();
        window.setTimeout(() => this.watchFromHome(), 800);
      },
      onCreate: (name, target) => this.createTable(name, target),
      onPlayOnline: (name) => this.playOnline(name),
      onCancelSearch: () => this.session?.cancelSearch(),
      onPlayBotsNow: () => this.session?.playBotsNow(),
      onJoinLink: (name, roomName) => this.joinTable(name, roomName),
      onEmote: (emote) => this.session?.sendEmote(emote),
      fanTop: () => this.hand.fanScreenTop(this.sceneManager.domElement),
      onStandings: (name, window) => this.showStandings(name, window),
      onStandingsClosed: () => {
        this.standingsOpen = false;
      },
      onClaimName: (name, openStandings) => this.claimPlayerName(name, openStandings),
      onAddBot: (seat) => this.session?.addBot(seat),
      onStartGame: () => this.session?.startGame(),
      onLeave: () => this.session?.leaveRoom(),
      onKick: (member) => this.session?.kick(member),
      onPartner: (member) => this.session?.makePartner(member),
      onBid: (bid) => this.session?.submitBid(bid),
      onPass: () => this.session?.submitBid("pass"),
      onTrump: (suit, cards) => this.chooseTrump(suit, cards),
      onExpose: () => this.session?.exposeTrump(),
      onNextHand: () => this.session?.nextHand(),
      onLeaveMatch: () => this.leaveMatch(),
      onReplaceBot: () => this.session?.resolveAbandon("replace"),
      onEndMatch: () => this.session?.resolveAbandon("close"),
      // a reload is the cleanest road home: the match is over, the stored
      // identity survives, and every scrap of scene state resets
      onGoHome: () => window.location.reload(),
      onPlayAgain: () => {
        const name = this.ui.currentPlayerName() || this.session?.displayName || "Player";
        this.endSession();
        this.dispatch({ _tag: "RoomLeft" });
        this.playOnline(name);
      },
      onCyclePacing: () => {
        const pacing = this.pacing.cycleSpeed();
        this.playArea.setPacing(pacing);
        return pacing;
      },
      onToggleMotion: () => {
        const pacing = this.pacing.toggleReduceMotion();
        this.applyMotionPreference(pacing);
        return pacing;
      },
      onArrangePreset: (preset) => this.applyArrangementPreset(preset),
      onArrangeCustom: () => this.startCustomArrangement(),
      onArrangeDone: () => this.finishCustomArrangement(),
      onStopWaiting: () => this.stopWaiting(),
      say: (text) => this.say(text),
      handTarget: () => this.handButtons.target(),
      releaseCard: () => this.handButtons.release(),
    });
    this.sceneManager.onPictureLost((lost) => this.pictureLost(lost));

    this.scoreElement = document.getElementById("score-value");
    this.tricksElement = document.getElementById("tricks-value");
    this.matchElement = document.getElementById("match-value");
    this.applyMotionPreference(this.pacing.profile());
    window.matchMedia?.("(prefers-reduced-motion: reduce)").addEventListener?.("change", () => {
      this.applyMotionPreference(this.pacing.profile());
    });
    this.ui.setHomeFan(this.homeFanCards());
    this.syncHud();
    this.sound.bindToggle(document.getElementById("sound-button"));
    // every button answers the finger with a tick (pointerdown beats click
    // so the sound lands on the press, not the release)
    document.addEventListener("pointerdown", (event) => {
      const target = event.target as HTMLElement | null;
      if (target?.closest?.("button")) this.sound.uiClick();
    });

    this.applyViewportLayout();
    window.addEventListener("resize", () => {
      this.applyViewportLayout();
    });
  }

  // Reduce motion is on by the player's choice or the device's: either way CSS,
  // the table's tweens and the effects all hear it here. Turning it on also
  // stops anything already running, which brings the HUD straight up to date.
  private applyMotionPreference(pacing: GamePacingProfile) {
    document.documentElement.classList.toggle("reduce-motion", pacing.reducedMotion);
    this.playArea.setPacing(pacing);
    this.ui.setPacing(pacing);
    this.ui.setMotion(pacing.reducedMotion, this.pacing.motionForcedByDevice());
    if (pacing.reducedMotion) this.feel.cancelAll();
  }

  // Four real cards for the home table: painted from the same art as the game
  // once it has loaded, face down until then.
  private homeFanCards(): HTMLCanvasElement[] {
    const cards = [
      { suit: "spades", rank: "J" },
      { suit: "hearts", rank: "A" },
      { suit: "diamonds", rank: "9" },
      { suit: "clubs", rank: "10" },
    ] as const;
    const faces = cards.map(() => document.createElement("canvas"));
    void this.zenTextures.waitForLoad().then(() => {
      cards.forEach(({ suit, rank }, index) => {
        const art = this.zenTextures.getCardTexture(suit, rank).image as HTMLCanvasElement;
        faces[index].width = art.width;
        faces[index].height = art.height;
        faces[index].getContext("2d")?.drawImage(art, 0, 0);
      });
    }, () => undefined);
    return faces;
  }

  // Seats, played-card lanes, and the hand all consume one screen-space
  // composition. The Three.js pieces are projected back onto the table plane.
  private applyViewportLayout() {
    const root = getComputedStyle(document.documentElement);
    const cutout = Math.max(...["left", "right"].map((side) => Number.parseFloat(root.getPropertyValue(`--cutout-${side}`)) || 0));
    this.tableLayout = responsiveTableLayout(window.innerWidth, window.innerHeight, cutout);
    this.table.getShadowPlane()?.position.setY(this.tableLayout.shadowY);
    this.hand.setWidthScale(this.tableLayout.handWidthScale);
    this.hand.setCardScale(this.tableLayout.handCardScale);
    this.hand.setScreenCenter(this.tableLayout.handCenter, this.tableLayout.viewport);
    this.fitHandAboveStatus();
    this.playArea.setCardScale(this.tableLayout.tableCardScale);
    this.layTrick();
    // a message up when the window changes finds its place again, among the cards' new places
    this.placeTableMessage(document.querySelector<HTMLElement>("#table-moment.visible"));
    // re-laying out the fan flattens a raised card — it must not stay armed
    this.dragControls.clearSelection();
    this.renderHandButtons();
  }

  // The trick is a cross between the partner and our hand, laid out from what
  // is on screen: the partner's card just under their ring, ours just above the fan, and the side seats
  // with their cards level with the middle of the two. So each card lies in front
  // of whoever threw it, and the partner's never sits down by ours. In a short window the side seats go up as
  // far as the reveal button needs, which the stylesheet puts just above the hand.
  private layTrick() {
    const canvas = this.sceneManager.domElement;
    const base = this.tableLayout;
    const fanTop = this.hand.fanScreenExtent(canvas, 8).top;
    const raisedTop = this.hand.raisedTop(canvas);
    const { width, height } = base.viewport;
    const sidesEnd = isShortLandscape(width, height) ? raisedTop - REVEAL_BAND : Infinity;
    let layout = base;
    // A card's size on screen depends on where it lies, so settle it twice.
    for (let pass = 0; pass < 2; pass++) {
      this.playArea.setViewportLayout(layout);
      const slots = this.playArea.slotScreenBounds(canvas, base.tableCardScale);
      const half = (seat: number) => (slots[seat].bottom - slots[seat].top) / 2;
      const topY = base.opponentSeats[2].y + base.markerSize / 2 + Math.max(10, half(2) * 0.3) + half(2);
      const bottomY = Math.min(base.playedCards[0].y, fanTop - Math.max(12, half(0) * 0.3) - half(0));
      const middle = Math.min((topY + bottomY) / 2, sidesEnd - half(1));
      layout = {
        ...base,
        opponentSeats: {
          1: { ...base.opponentSeats[1], y: middle },
          2: base.opponentSeats[2],
          3: { ...base.opponentSeats[3], y: middle },
        },
        playedCards: {
          0: { ...base.playedCards[0], y: bottomY },
          1: { ...base.playedCards[1], y: middle },
          2: { ...base.playedCards[2], y: topY },
          3: { ...base.playedCards[3], y: middle },
        },
      };
    }
    this.tableLayout = layout;
    this.playArea.setViewportLayout(layout);
    this.dealerDeck.setLayout(layout);
    this.positionSeatAnchors();
    // The middle of the trick's cross, where a message covers the least.
    document.documentElement.style.setProperty(
      "--table-middle",
      `${(layout.playedCards[0].y + layout.playedCards[2].y) / 2}px`
    );
    document.documentElement.style.setProperty("--raised-top", `${raisedTop}px`);
  }

  // The light that throws the cards' shadows, as a direction, and the plane
  // that catches them.
  private shadowCaster() {
    const light = this.lighting.getDirectionalLight();
    const plane = this.table.getShadowPlane();
    return light && plane
      ? { light: light.target.position.clone().sub(light.position).normalize(), planeY: plane.position.y }
      : undefined;
  }

  // The status line sits under the hand. Where a full fan, with the shadow it
  // throws, would reach down onto the line's words, the fan rises clear of them.
  private fitHandAboveStatus() {
    const status = document.getElementById("status-line")?.getBoundingClientRect();
    if (!status || status.height === 0) return;
    const canvas = this.sceneManager.domElement;
    // A turn prompt is set larger than other news, so the line grows a little each way.
    const statusTop = status.top - 5;
    const gap = 6;
    for (let attempt = 0; attempt < 3; attempt++) {
      const fan = this.hand.fanScreenExtent(canvas, 8, this.shadowCaster());
      const beside = fan.right <= status.left || fan.left >= status.right;
      const overlap = fan.bottom + gap - statusTop;
      if (beside || overlap <= 0.5) return;
      const handCenter = {
        x: this.tableLayout.handCenter.x,
        y: this.tableLayout.handCenter.y - overlap,
      };
      this.tableLayout = { ...this.tableLayout, handCenter };
      this.hand.setScreenCenter(handCenter, this.tableLayout.viewport);
    }
  }

  // Where a message of this size can sit on the table with nothing under it:
  // in the middle of the trick's cross, between the trick (or, without one, the side seats) and the hand, between
  // the partner and their card, or else beside the cross (between its cards or outside them) on the side nearest
  // `side` (the trick's winner). While there are cards on the table it keeps off every card's lane (a winning
  // card grows a little), and always off the fan (raised cards included) and the seats, with the
  // calls they make. Null when nowhere is free.
  private freeTableSpot(width: number, height: number, side: PlayerIndex | null = null): ScreenPoint | null {
    // A prompt up takes its own place (and the stylesheet already seats a message clear of it).
    for (const id of ["bid-panel", "trump-panel"]) {
      const panel = document.getElementById(id);
      if (panel && !panel.classList.contains("hidden")) return null;
    }
    const canvas = this.sceneManager.domElement;
    const slots = this.playArea.slotScreenBounds(canvas, this.tableLayout.tableCardScale * 1.12);
    const fan = this.hand.fanScreenExtent(canvas, 8);
    // Between the deal and the first lead the middle is free: a deal's note goes once a card is played.
    const cardsDown = this.playArea.tableCards().length > 0;
    const blocked: Array<{ left: number; top: number; right: number; bottom: number }> = cardsDown ? [...slots] : [];
    const reveal = document.getElementById("expose-button")?.getBoundingClientRect();
    if (reveal && reveal.width > 0) blocked.push(reveal);
    let partnerBottom = 0;
    let sidesBottom = 0;
    for (const seat of [1, 2, 3] as const) {
      const label = document.getElementById(`seat-label-${seat}`);
      if (!label?.classList.contains("visible")) continue;
      for (const part of label.querySelectorAll<HTMLElement>(".seat-marker, .player-copy, .partner-tag")) {
        const rect = part.getBoundingClientRect();
        if (rect.width === 0) continue;
        blocked.push(rect);
        if (seat === 2) partnerBottom = Math.max(partnerBottom, rect.bottom);
        else sidesBottom = Math.max(sidesBottom, rect.bottom);
      }
      // In the auction a call (a bid's seal, "Pass") and the turn word sit beside the ring, on the
      // table's side. Once cards are down a side seat's turn word goes under its name.
      const marker = label.querySelector<HTMLElement>(".seat-marker")?.getBoundingClientRect();
      const auction = this.model.phase === "bidding" || (this.model.phase === "choosing-trump" && this.model.hand.length < 8);
      if (marker && (auction || seat === 2)) {
        const reach = 130;
        blocked.push(
          seat === 1
            ? { left: marker.left - reach, right: marker.left, top: marker.top, bottom: marker.bottom }
            : { left: marker.right, right: marker.right + reach, top: marker.top, bottom: marker.bottom }
        );
      }
    }
    const margin = 6;
    const fits = ({ x, y }: ScreenPoint) => {
      const box = {
        left: x - width / 2 - margin,
        right: x + width / 2 + margin,
        top: y - height / 2 - margin,
        bottom: y + height / 2 + margin,
      };
      if (box.left < 0 || box.right > window.innerWidth || box.top < 0 || box.bottom > fan.top) return false;
      return blocked.every(
        (rect) =>
          rect.right <= box.left || rect.left >= box.right || rect.bottom <= box.top || rect.top >= box.bottom
      );
    };
    const centreX = window.innerWidth / 2;
    const middleY = (slots[2].bottom + slots[0].top) / 2;
    const column = { left: Math.min(slots[0].left, slots[2].left), right: Math.max(slots[0].right, slots[2].right) };
    const leftGap = { x: (slots[3].right + column.left) / 2, y: (slots[3].top + slots[3].bottom) / 2 };
    const rightGap = { x: (column.right + slots[1].left) / 2, y: (slots[1].top + slots[1].bottom) / 2 };
    // where the trick lies close together, the room is between a side seat and their card
    const seatEdge = this.tableLayout.opponentSeats[3].x + this.tableLayout.markerSize / 2;
    const leftOfTrick = { x: (seatEdge + slots[3].left) / 2, y: leftGap.y };
    const rightOfTrick = { x: window.innerWidth - leftOfTrick.x, y: rightGap.y };
    // or beside our own card, which lies lower than theirs
    const rightOfOurs = { x: (slots[0].right + window.innerWidth - seatEdge) / 2, y: (slots[1].bottom + fan.top) / 2 };
    const leftOfOurs = { x: window.innerWidth - rightOfOurs.x, y: rightOfOurs.y };
    const candidates: ScreenPoint[] = [
      { x: centreX, y: middleY },
      ...(cardsDown ? [] : [{ x: centreX, y: (sidesBottom + fan.top) / 2 }]),
      { x: centreX, y: (slots[0].bottom + fan.top) / 2 },
      { x: centreX, y: (partnerBottom + slots[2].top) / 2 },
      ...(side === 3
        ? [leftGap, rightGap, leftOfTrick, rightOfTrick, leftOfOurs, rightOfOurs]
        : [rightGap, leftGap, rightOfTrick, leftOfTrick, rightOfOurs, leftOfOurs]),
    ];
    return candidates.find(fits) ?? null;
  }

  // A table message as the game shows one, placed for what's on the table now (for the layout tests).
  showTableMessage(title: string, detail: string) {
    this.ui.showTableMoment("", title, detail, 60_000, true);
    this.placeTableMessage(document.getElementById("table-moment"));
  }

  // Puts a table message where nothing lies under it, if there is such a place.
  private placeTableMessage(element: HTMLElement | null, side: PlayerIndex | null = null) {
    if (!element) return;
    element.style.top = "";
    element.style.left = "";
    // As it comes, then on one line (kept narrow for the room between the side
    // seats, out of their way it needn't be), then on two (beside the cross).
    let spot: ScreenPoint | null = null;
    for (const maxWidth of ["", "calc(100vw - 24px)", "150px", "138px"]) {
      element.style.maxWidth = maxWidth;
      spot = this.freeTableSpot(element.offsetWidth, element.offsetHeight, side);
      if (spot !== null) break;
    }
    if (spot === null) {
      element.style.maxWidth = "";
      return;
    }
    element.style.top = `${spot.y}px`;
    element.style.left = `${spot.x}px`;
  }

  private positionSeatAnchors() {
    for (const seat of [1, 2, 3] as const) {
      const label = document.getElementById(`seat-label-${seat}`);
      const anchor = this.tableLayout.opponentSeats[seat];
      if (!label) continue;
      label.style.left = `${anchor.x}px`;
      label.style.top = `${anchor.y}px`;
    }
  }

  private cardIsPlayable(card: Card): boolean {
    if (this.mockMode) return true;
    const cardId = card.mesh.userData.modelId as string | undefined;
    const model = cardId ? this.model.hand.find((handCard) => handCard.id === cardId) : undefined;
    return model !== undefined && isLegalPlay(this.model, model);
  }

  // While the server waits on our play, unplayable cards fade; any other
  // time the whole hand sits at full strength.
  private renderLegality() {
    const playing = !this.mockMode && this.model.pendingRequest?.kind === "play";
    for (const card of this.hand.getCards()) {
      card.setDimmed(playing && !this.cardIsPlayable(card));
    }
    this.hand.setLifted(
      playing && !this.arranging ? this.legalCardIds() : [],
      this.pacing.profile().reducedMotion
    );
    // raised cards reach higher: the reveal button and our call rise off them
    this.ui.keepOffCards();
  }

  // Who the bid to beat belongs to, for the bid panel to name. Display only: the server sets the minimum.
  private bidHolder(): { name: string; partner: boolean } | null {
    const holder = this.model.highBidder;
    if (holder === null || holder === 0) return null;
    return { name: this.seatName(holder), partner: holder === 2 };
  }

  // "You" for ourselves, the player's name (set at deal time) otherwise. For the table's sentences.
  private seatName(playerIndex: PlayerIndex): string {
    if (playerIndex === 0) return "You";
    return inSentence(this.model.seatNames?.[playerIndex] ?? SEAT_NAMES[playerIndex]);
  }

  // Build each opponent as one projected seat: the avatar is centered inside
  // a fixed DOM enso, with identity and the auction action attached. Keeping
  // seats in screen space makes their size and card clearance deterministic.
  private positionSeatLabels() {
    for (const seat of [1, 2, 3] as const) {
      const label = document.getElementById(`seat-label-${seat}`);
      if (!label) continue;
      const names = this.model.seatNames;
      const members = this.model.seatMembers;
      if (!names || !members) {
        label.classList.remove("visible");
        continue;
      }
      const profile = playerProfile(members[seat] ?? "", members);
      const identity = createPlayerIdentity(profile, "table");
      const action = document.createElement("span");
      action.id = `seat-action-${seat}`;
      action.className = "seat-action";
      label.replaceChildren(identity);
      if (seat === 2) {
        const tag = document.createElement("span");
        tag.className = "partner-tag";
        tag.textContent = "your partner";
        label.append(tag);
      }
      label.append(action);
      label.classList.add("visible");
    }
    this.positionSeatAnchors();
    fitNames(document);
    this.setActiveSeat(this.model.activePlayer);
  }

  // New names go into the seats as they stand: building them again would drop the bids beside them.
  private renameSeats() {
    const members = this.model.seatMembers;
    if (!members) return;
    for (const seat of [1, 2, 3] as const) {
      const label = document.getElementById(`seat-label-${seat}`);
      const profile = playerProfile(members[seat] ?? "", members);
      const name = label?.querySelector(".player-display-name");
      const avatar = label?.querySelector(".player-avatar");
      if (name) name.textContent = profile.displayName;
      if (avatar) avatar.textContent = profile.avatar;
    }
    this.positionSeatAnchors();
    fitNames(document);
    this.setActiveSeat(this.model.activePlayer);
    this.syncHud();
  }

  // Whose turn it is should read at a glance: the seat lights up and says what it's doing,
  // and the bottom line says it in words.
  private setActiveSeat(playerIndex: PlayerIndex | null) {
    const doing = this.turnWord(playerIndex);
    for (const seat of [1, 2, 3] as const) {
      const label = document.getElementById(`seat-label-${seat}`);
      label?.classList.toggle("active", seat === playerIndex);
      // A side seat says it under its name: beside the ring is where its card lands.
      const copy = label?.querySelector(".player-copy");
      if (seat === playerIndex) {
        label?.setAttribute("data-turn", doing);
        copy?.setAttribute("data-turn", doing);
        // Their last call is stale now, and this is where the turn is shown.
        document.getElementById(`seat-action-${seat}`)?.classList.remove("visible");
      } else {
        label?.removeAttribute("data-turn");
        copy?.removeAttribute("data-turn");
      }
    }
    const line =
      playerIndex !== null && playerIndex !== 0 ? `${this.seatName(playerIndex)} is ${doing}` : "";
    if (this.turnLine) this.ui.clearStatus(this.turnLine);
    this.turnLine = line;
    if (line) this.ui.status(line);
  }

  private turnWord(playerIndex: PlayerIndex | null): string {
    switch (this.model.phase) {
      case "bidding":
        return "bidding";
      case "choosing-trump":
        // Only the chooser hears that trump is set: to everyone else the phase
        // lingers until their own first play, while the others already play.
        // The last four cards come once trump is set.
        return this.model.hand.length < 8 && (playerIndex === null || playerIndex === this.model.bidWinner)
          ? "choosing trump"
          : "playing";
      default:
        return "playing";
    }
  }

  public showStartScreen() {
    this.ui.showStartScreen();
  }

  // An invite link was opened: any start screen shown from here on leads
  // with that table (set even when a rejoin runs first, so its fallback
  // start screen still carries the invite).
  public setJoinTarget(roomName: string) {
    this.ui.setJoinTarget(roomName);
  }

  // An invite link: ask the server about its table first, so a full, finished or closed one says so on the
  // start screen instead of offering a join that can only fail.
  public prepareJoinLink(roomName: string) {
    this.ui.setJoinTarget(roomName, "checking");
    this.ui.showStartScreen();
    void this.explainTable(roomName, false);
  }

  // Shows what the link's table is up to: a table with a seat free gets its join button back, any other
  // says why not. refused: a join was just turned away, so a server that can't say means the table is gone.
  private async explainTable(roomName: string, refused: boolean) {
    const status = await checkTable(roomName);
    if (status?.state === "open") this.ui.setJoinTarget(roomName, status);
    else if (status !== null) this.ui.showTableUnavailable(roomName, status.state);
    else if (refused) this.ui.showTableUnavailable(roomName, "gone");
    else this.ui.setJoinTarget(roomName, null);
  }

  public startMock() {
    this.mockMode = true;
    const program = Effect.gen(this, function* () {
      yield* this.loadTextures();
      yield* mockGameProgram((action) => this.dispatch(action));
    });
    this.mockFiber = Effect.runFork(program);
  }

  public createTable(playerName: string, target = 6) {
    if (!this.tableCanShow(() => this.createTable(playerName, target))) return;
    const session = this.sessionFor(playerName);
    if (!session.canSitDown()) return;
    session.tableTarget = target;
    this.ui.showWaiting("create");
    session.createRoom();
  }

  // Play online: the server looks for people searching right now, and fills
  // the seats it can't with bots. Everything after the search is a match like
  // any other.
  public playOnline(playerName: string) {
    if (!this.tableCanShow(() => this.playOnline(playerName))) return;
    this.sessionFor(playerName).findMatch();
  }

  // Page load found an interrupted match in localStorage: reconnect under
  // the exact email that holds the seat and ask for the snapshot.
  public rejoinMatch(playerName: string, email: string) {
    if (!this.tableCanShow(() => this.rejoinMatch(playerName, email))) return;
    this.ui.showWaiting("rejoin");
    this.sessionFor(playerName, email).rejoin();
  }

  // The same for a friends' table we were waiting at.
  public returnToTable(playerName: string, email: string, roomName: string) {
    if (!this.tableCanShow(() => this.returnToTable(playerName, email, roomName))) return;
    this.ui.showWaiting("return");
    this.sessionFor(playerName, email).returnToTable(roomName);
  }

  // An invite link: connect and sit straight down at the named table.
  public joinTable(playerName: string, roomName: string) {
    if (!this.tableCanShow(() => this.joinTable(playerName, roomName))) return;
    const session = this.sessionFor(playerName);
    if (!session.canSitDown()) return;
    this.ui.showWaiting("join");
    session.join(roomName);
  }

  // Nobody should be seated at a table they can't see: the others would be left waiting for them.
  private tableCanShow(retry: () => void): boolean {
    if (this.sceneManager.canDraw()) return true;
    const inMatch = storedActiveMatch() !== null;
    this.ui.showNotice({
      title: "This browser can't show the table",
      text:
        "The cards need 3D graphics (WebGL), which is off or missing here. Update your browser, or try another " +
        "one. If you turned off graphics acceleration in its settings, turn it back on.",
      main: { label: "Try again", run: retry },
      other: inMatch
        ? { label: "Abandon the match", run: () => this.stopWaiting() }
        : { label: "Back", run: () => this.stopWaiting() },
      offerApp: true,
    });
    return false;
  }

  // The browser stopped drawing the table in the middle of a match and hasn't started again.
  private pictureLost(lost: boolean) {
    if (this.pictureTimer !== null) window.clearTimeout(this.pictureTimer);
    this.pictureTimer = null;
    if (!lost) return this.ui.hideNotice("picture");
    this.pictureTimer = window.setTimeout(() => {
      // a page in the background gets its picture back once it's looked at
      if (document.hidden) return this.pictureLost(true);
      this.pictureTimer = null;
      if (this.model.seatNames === null || this.model.phase === "finished") return;
      this.ui.showNotice({
        id: "picture",
        title: "The table can't be drawn",
        text: "Your browser stopped drawing it. Your match is still running: load the page again to go back to it.",
        main: { label: "Load again", run: () => window.location.reload() },
        other: { label: "Abandon the match", run: () => this.leaveMatch() },
      });
    }, PICTURE_WAIT_MS);
  }

  // The standings panel: ask over the live session, or connect for it.
  public showStandings(playerName: string, window: StandingsWindow = "week") {
    this.standingsOpen = true;
    this.sessionFor(playerName).requestStandings(window);
  }

  private claimPlayerName(playerName: string, openStandings: boolean) {
    const clean = playerName.trim();
    const low = clean.toLowerCase();
    if (!clean || low === "player" || low === "guest") return;
    if (openStandings) {
      this.showStandings(clean, this.session?.standingsWindow ?? "week");
    } else {
      this.standingsOpen = false;
      this.session?.rename(clean);
      this.session?.requestStandings();
    }
  }

  // The connection we have, or a new one on its way. What to do with it is asked at once: the session keeps the
  // request until it is connected.
  private sessionFor(playerName: string, email?: string): GameSession {
    if (this.session) {
      this.session.rename(playerName);
      return this.session;
    }
    this.mockMode = false;
    this.session = new GameSession(
      {
        dispatch: (action) => this.dispatch(action),
        getModel: () => this.model,
        getPacing: () => this.pacing.profile(),
        status: (text) => {
          this.ui.status(text);
          // The start screen and the holding screens speak for themselves, and the deal has its cards to tell.
          const here = this.model.phase === "lobby" || this.model.seatNames !== null;
          if (here && text !== "Dealing…" && text !== "Starting…") this.say(text);
        },
        presentDeal: (firstBidder, firstPacket) => this.presentDeal(firstBidder, firstPacket),
        emote: (seat, emote) => this.showEmote(seat, emote),
        turnTimer: (seat, deadline) => this.setTurnDeadline(seat === 0 ? deadline : null),
        dealTimer: (deadline) => this.ui.setDealDeadline(deadline),
        dealtForUs: () => {
          this.ui.status("Time's up — the next hand is dealt", true);
          this.say("Time's up. The next hand is dealt.");
        },
        nameSet: (name, typed) => this.ui.nameAnswered(name, typed),
        cardReturned: (reason) => this.ui.showPlayHint(reason, 2600),
        replaced: (place) => this.playingElsewhere(place),
        broken: () => this.startOver(),
        // said once the server's pick for us shows: a card being played clears the table's notes
        timedOut: (seat) => {
          if (seat === 0) this.playedForUs = true;
        },
        standings: (data) => {
          if (this.model.phase === "finished") {
            this.ui.updateMatchOverStandings(data, this.lastMatchEarnedPts);
          }
          if (!this.standingsOpen) return;
          this.ui.clearStatus("Connecting…");
          this.ui.showStandings(data);
        },
        leaderboard: (rows) => {
          this.ui.clearStatus("Connecting…");
          this.ui.showLeaderboard(rows);
        },
        seatAbandoned: (name) => {
          this.setTurnDeadline(null); // the turn's clock stands still for the vote, and starts again after it
          this.ui.showAbandonPanel(name);
          this.say("Replace them with a bot, or end the match?");
        },
        players: (event) => this.players.handle(event),
        connected: () => {
          this.session?.watchPlayers(!document.hidden);
          this.players.connected();
        },
        joinRefused: (roomName) => void this.explainTable(roomName, true),
        seatResolved: () => {
          this.ui.hideAbandonPanel();
          // the deal-button duty may just have moved to (or away from) us
          if (this.model.phase === "hand-finished") {
            this.ui.setNextHandRole(
              actingHostEmail(this.model.members) === (this.session?.email ?? "")
            );
          }
        },
      },
      playerName,
      email
    );
    const session = this.session;
    Effect.runFork(
      Effect.gen(this, function* () {
        yield* this.loadTextures();
        session.start();
      })
    );
    return session;
  }

  // Float an emote bubble by its sender's seat: opponents at their enso
  // markers, our own from the bottom edge (clear of the bid/result panels).
  private showEmote(seat: PlayerIndex, emote: string) {
    const label = seat === 0 ? null : document.getElementById(`seat-label-${seat}`);
    const rect = label?.getBoundingClientRect();
    const screen = seat === 0
      ? this.ownEmoteSpot()
      : rect
        ? { x: rect.left + rect.width / 2, y: rect.top + rect.height / 2 }
        : null;
    if (!screen) return;
    this.sound.emote();
    if (seat !== 0) this.announcer.say({ text: `${this.seatName(seat)} sends: ${emote}.`, minor: true });
    this.ui.showEmoteAt(seat, screen.x, screen.y, emote);
  }

  // Ours rises from just above the button it was sent with, off the hand and
  // the trick. Where a seat's name sits above that button (a phone on its
  // side) it rises from beside the button instead.
  private ownEmoteSpot(): ScreenPoint | null {
    const button = document.getElementById("emote-button")?.getBoundingClientRect();
    if (!button || button.width === 0) return null;
    const above = { x: button.left + button.width / 2, y: button.top - 30 };
    // the bubble's path: it is ~46px across and drifts ~80px up as it fades
    const path = { left: above.x - 26, right: above.x + 26, top: above.y - 110, bottom: above.y + 26 };
    // A name's box is as wide as the name, but a turn word ("playing…") may come
    // in under it while the bubble rises: keep clear of the wider of the two.
    const parts = [...document.querySelectorAll<HTMLElement>(".seat-name-label.visible .player-copy, .seat-name-label.visible .seat-marker")]
      .map((part) => part.getBoundingClientRect())
      .map((rect) => {
        const centre = (rect.left + rect.right) / 2;
        return { left: Math.min(rect.left, centre - 48), right: Math.max(rect.right, centre + 48), top: rect.top, bottom: rect.bottom + 24 };
      });
    const inTheWay = parts.some((rect) => rect.right > path.left && rect.left < path.right && rect.bottom > path.top && rect.top < path.bottom);
    if (!inTheWay) return above;
    // Beside the button instead, left of whatever stands above it.
    const y = button.top + button.height / 2;
    const besideTop = y - 110;
    const leftmost = parts
      .filter((rect) => rect.bottom > besideTop && rect.top < y + 26 && rect.right > button.left - 80)
      .reduce((left, rect) => Math.min(left, rect.left), button.left);
    return { x: Math.min(button.left - 34, leftmost - 28), y };
  }

  public getModel(): GameModel {
    return this.model;
  }

  // sound attempt counters + mute state, for the debug bridge and UI tests
  public soundState(): Record<string, number | boolean> {
    return { ...this.sound.played, muted: this.sound.isMuted() };
  }

  public getSession(): GameSession | null {
    return this.session;
  }

  public arrangementState() {
    return {
      available: this.arrangementAvailable,
      arranging: this.arranging,
      mode: this.arrangementMode,
      order: this.hand.orderIds(),
    };
  }

  public arrangeCards(mode: ArrangementMode): boolean {
    if (mode === "custom") return this.startCustomArrangement();
    return this.applyArrangementPreset(mode);
  }

  private say(text: string) {
    // the suit's name is there too
    this.announcer.say(text.replace(/[♠♥♦♣]\uFE0E?\s*/g, "").trim());
  }

  // The hand's buttons and the words for the table, kept up with the model and with the cards' places.
  private renderHandButtons() {
    const boxes = this.hand.slotScreenBounds(this.sceneManager.domElement);
    const cards = this.hand.orderIds().flatMap((id) => this.model.hand.find((card) => card.id === id) ?? []);
    this.handButtons.render(
      cards.map((card) => ({
        id: card.id,
        name: handCardName(this.model, card),
        playable: isLegalPlay(this.model, card),
        box: boxes.get(card.id) ?? null,
      })),
      this.arranging
    );
  }

  private renderTableWords() {
    const root = document.getElementById("table-words");
    if (!root || this.model.seatNames === null) return;
    const lines = root.querySelectorAll("p");
    tableWords(this.model).forEach((text, index) => {
      const line = lines[index] ?? root.appendChild(document.createElement("p"));
      if (line.textContent !== text) line.textContent = text;
    });
    document.getElementById("contract")?.setAttribute("aria-label", contractWords(this.model));
  }

  // Enter or Space on a card's button, or a screen reader's press: the same as a click on the card.
  private pressCard(id: string) {
    const card = this.hand.getCards().find((handCard) => handCard.mesh.userData.modelId === id);
    if (!card) return;
    if (this.cardIsPlayable(card)) {
      this.tryPlayCard(card);
      return;
    }
    const why = unplayableReason(this.model);
    if (why) this.ui.showPlayHint(why);
    else this.say(whyNot(this.model));
  }

  private moveCardBy(id: string, by: number) {
    const cards = this.hand.getCards();
    const at = cards.findIndex((card) => card.mesh.userData.modelId === id);
    if (at < 0 || !this.arranging) return;
    this.hand.moveCard(cards[at], at + by);
    this.hand.arrangeCards();
    this.saveArrangement();
  }

  private applyArrangementPreset(preset: ArrangementPreset): boolean {
    if (!this.arrangementAvailable) return false;
    if (preset === "trump" && this.model.trumpSuit === null) return false;
    this.arranging = false;
    this.arrangementMode = preset;
    this.dragControls.clearSelection();
    this.ui.setArranging(false);
    this.ui.setArrangementSelection(preset);
    this.hand.setOrder(
      arrangedCardIds(this.model.hand, preset, {
        trumpSuit: this.model.trumpSuit,
        dealOrder: this.dealOrderIds,
      })
    );
    this.saveArrangement();
    return true;
  }

  private startCustomArrangement(): boolean {
    if (!this.arrangementAvailable) return false;
    this.dragControls.clearSelection();
    // A preset may still be tweening. Custom hit-testing must immediately
    // agree with the logical slot order before the first drag begins, so
    // nothing stays lifted out of the fan either.
    this.hand.setLifted([], true);
    this.hand.arrangeCards(null, true, 0);
    this.arranging = true;
    this.arrangementMode = "custom";
    this.ui.setArranging(true);
    this.ui.setArrangementSelection("custom");
    this.saveArrangement();
    this.renderHandButtons();
    if (this.ui.focus.active) this.say("Press Enter to pick up a card, and Escape when you are done.");
    return true;
  }

  private finishCustomArrangement() {
    this.dragControls.clearSelection();
    this.hand.arrangeCards();
    this.arranging = false;
    this.ui.setArranging(false);
    this.renderLegality(); // back to playing: the playable cards rise again
    this.saveArrangement();
    this.renderHandButtons();
  }

  private enableArrangement() {
    if (this.model.hand.length === 0) return;
    this.arrangementAvailable = true;
    if (this.dealOrderIds.length === 0) {
      this.dealOrderIds = this.model.hand.map((card) => card.id);
    }
    this.ui.setArrangeAvailable(true, this.model.trumpSuit !== null);
    this.saveArrangement();
  }

  private resetArrangement(clearStored = true) {
    this.arrangementAvailable = false;
    this.arranging = false;
    this.arrangementMode = "deal";
    this.dealOrderIds = [];
    this.dragControls.clearSelection();
    this.ui.setArrangeAvailable(false, false);
    this.ui.setArrangementSelection("deal");
    if (clearStored) this.clearStoredArrangement();
  }

  private saveArrangement() {
    if (!this.arrangementAvailable || !this.session || !this.model.roomName) return;
    try {
      localStorage.setItem(
        ARRANGEMENT_KEY,
        JSON.stringify({
          email: this.session.email,
          room: this.model.roomName,
          handNumber: this.model.handNumber,
          mode: this.arrangementMode,
          dealOrder: this.dealOrderIds,
          visualOrder: this.hand.orderIds(),
        })
      );
    } catch {
      // Arrangement remains usable when browser storage is unavailable.
    }
  }

  private restoreArrangement(): boolean {
    if (!this.session || !this.model.roomName) return false;
    try {
      const raw = localStorage.getItem(ARRANGEMENT_KEY);
      if (!raw) return false;
      const stored = JSON.parse(raw) as {
        readonly email?: string;
        readonly room?: string;
        readonly handNumber?: number;
        readonly mode?: ArrangementMode;
        readonly dealOrder?: string[];
        readonly visualOrder?: string[];
      };
      const modes: readonly ArrangementMode[] = ["suit", "strength", "trump", "deal", "custom"];
      if (
        stored.email !== this.session.email ||
        stored.room !== this.model.roomName ||
        stored.handNumber !== this.model.handNumber ||
        !stored.mode ||
        !modes.includes(stored.mode)
      ) {
        return false;
      }
      this.arrangementMode = stored.mode;
      this.ui.setArrangementSelection(stored.mode);
      this.dealOrderIds = Array.isArray(stored.dealOrder)
        ? stored.dealOrder
        : this.model.hand.map((card) => card.id);
      if (stored.mode === "custom") {
        if (Array.isArray(stored.visualOrder)) this.hand.setOrder(stored.visualOrder);
      } else if (stored.mode !== "trump" || this.model.trumpSuit !== null) {
        this.hand.setOrder(
          arrangedCardIds(this.model.hand, stored.mode, {
            trumpSuit: this.model.trumpSuit,
            dealOrder: this.dealOrderIds,
          })
        );
      }
      return true;
    } catch {
      return false;
    }
  }

  private clearStoredArrangement() {
    try {
      localStorage.removeItem(ARRANGEMENT_KEY);
    } catch {
      // Nothing else depends on this optional local preference.
    }
  }

  // The connection died while a match or a waiting table of ours is still stored (a deploy, a server blip,
  // flaky wifi): keep trying to go back. The loop ends by itself: with the table restored, or with the server's
  // word that it's gone, which clears what is stored.
  private scheduleReturn() {
    this.ui.status("Connection lost — trying to rejoin…");
    this.clearReturnTimer();
    const wait = this.returnTries++ === 0 ? FIRST_RETURN_MS : RETURN_MS;
    this.returnTimer = window.setTimeout(() => this.comeBack(), wait);
  }

  private clearReturnTimer() {
    if (this.returnTimer !== null) window.clearTimeout(this.returnTimer);
    this.returnTimer = null;
  }

  private endSession() {
    this.session?.destroy();
    this.session = null;
    this.players.offline();
  }

  // The start screen shows a player who has been here before how many others are online. So it connects, without a
  // word, and a failure just leaves the number out.
  private watchFromHome() {
    const name = this.ui.homeName();
    if (this.session || this.mockMode || document.hidden || !name || !storedPlayerName()) return;
    if (this.returnTimer !== null || Date.now() < this.nextWatch) return;
    this.nextWatch = Date.now() + WATCH_AGAIN_MS;
    this.sessionFor(name);
  }

  // The page went to the back, or came to the front.
  public looking(here: boolean) {
    this.session?.watchPlayers(here);
    if (here) this.watchFromHome();
  }

  // An invite says yes to a table: we get up from our own first.
  private sitWith(roomName: string) {
    this.session?.standUp();
    this.joinTable(this.ui.currentPlayerName() || this.session?.displayName || "Player", roomName);
  }

  private startWithBots() {
    if (!this.session || !this.model.isHost) return;
    if (this.model.members.length >= 4) return this.session.startGame();
    this.bringBots = true;
    for (let seat = this.model.members.length; seat < 4; seat++) this.session.addBot();
  }

  // What the players screen shows of our table, and what waits for it to change.
  private tableChanged() {
    const { phase, members, seatNames } = this.model;
    const playing = seatNames !== null || (this.model.online ?? false) || this.model.search !== null;
    this.players.tableChanged(this.model, this.session?.email ?? "", playing && phase !== "finished");
    if (phase !== "lobby") this.bringBots = false;
    else if (this.bringBots && members.length >= 4) {
      this.bringBots = false;
      this.session?.startGame();
    }
  }

  private comeBack() {
    this.returnTimer = null;
    if (this.session) return;
    const match = storedActiveMatch();
    const lobby = storedLobby();
    // left or finished in another tab meanwhile
    if (!match && !lobby) return this.dispatch({ _tag: "RoomLeft" });
    if (playingInAnotherTab()) return this.playingElsewhere(match ? "match" : "lobby");
    const name = storedPlayerName() ?? "Player";
    if (match) this.sessionFor(name, match.email).rejoin();
    else if (lobby) this.sessionFor(name, lobby.email).returnToTable(lobby.room);
  }

  // The player is back on the page, or the network is: find out now whether we are still connected.
  public wake() {
    if (this.session) this.session.nudge();
    else if (this.returnTimer !== null) {
      this.clearReturnTimer();
      this.comeBack();
    }
  }

  // Another tab is playing: everything here stops until the player asks for the seat back. Doing that by
  // ourselves would have the two tabs taking it from each other for ever.
  private playingElsewhere(place: SessionPlace) {
    this.endSession();
    if (place === "none") return; // nothing here to stop: a start screen, or a match that is over
    this.model = initialGameModel;
    this.clearTableScene(false);
    this.ui.status("");
    this.ui.showNotice({
      title: "Playing in another tab",
      text: "Your game is open in another tab or window. You can carry on there, or here.",
      main: { label: "Play here", run: () => this.playHere(place) },
    });
  }

  private playHere(place: SessionPlace) {
    const name = storedPlayerName() ?? "Player";
    const match = storedActiveMatch();
    const lobby = storedLobby();
    if (match) this.rejoinMatch(name, match.email);
    else if (lobby) this.returnToTable(name, lobby.email, lobby.room);
    else if (place === "search") this.playOnline(name);
    else {
      this.ui.showStartScreen();
      if (place === "match") this.ui.status("That match has ended.");
    }
  }

  // The session hit an error, reported it and let go: what the table shows can't be trusted. Coming back
  // brings it afresh from the server, but an error that keeps coming back would do that for ever.
  private startOver() {
    const now = Date.now();
    this.repairs = [...this.repairs.filter((at) => now - at < REPAIR_WINDOW_MS), now];
    if (this.repairs.length <= MAX_REPAIRS) {
      try {
        const returning = storedActiveMatch() !== null || storedLobby() !== null;
        this.dispatch({ _tag: "PhaseChanged", phase: "idle" });
        if (!returning) this.ui.status("Something went wrong. Try again.");
        return;
      } catch {
        // even clearing the table fails: only a fresh page will do
      }
    }
    this.endSession();
    this.clearReturnTimer();
    const inMatch = storedActiveMatch() !== null;
    this.ui.showNotice({
      title: "Something went wrong",
      text: inMatch
        ? "The table keeps running into a problem. Your match is still running: load the page again to go back to it."
        : "The game keeps running into a problem. Load the page again to carry on.",
      main: { label: "Load again", run: () => window.location.reload() },
      ...(inMatch ? { other: { label: "Abandon the match", run: () => this.stopWaiting() } } : {}),
    });
  }

  // Walk away from a running match: tell the server (an explicit leave
  // aborts for everyone at once — no reconnect grace), close our socket,
  // and reset to the start screen. The next create or search builds a fresh
  // session.
  public leaveMatch() {
    if (!this.session) return;
    this.session.leaveGame();
    this.endSession();
    this.dispatch({ _tag: "RoomLeft" });
    this.ui.status("You left the match.");
  }

  // The way out of a holding screen: gives up the match or the table we were on our way back to, or calls off a
  // table we had asked for. A retry may be mid-flight, or its connection live again: leaving a match is said on
  // it if so, and on the next one if not (see leaveGame).
  private stopWaiting() {
    this.clearReturnTimer();
    const said = storedActiveMatch() ? "You left the match." : storedLobby() ? "You left the table." : "";
    if (storedActiveMatch() && this.session) this.session.leaveGame();
    else this.session?.destroy();
    abandonStoredMatch();
    rememberLobby(null);
    this.session = null;
    this.dispatch({ _tag: "RoomLeft" });
    this.ui.status(said);
  }

  private clearDecidedFallback() {
    if (this.decidedFallbackTimer !== null) {
      window.clearTimeout(this.decidedFallbackTimer);
      this.decidedFallbackTimer = null;
    }
  }

  // Sweep every scrap of an in-progress game out of the scene and the
  // overlay; the model reset (RoomLeft / idle) happens in the reducer.
  private clearTableScene(clearArrangementStorage = true) {
    this.clearDecidedFallback();
    this.setTurnDeadline(null);
    this.playedForUs = false;
    this.feel.cancelAll();
    this.dealerDeck.clear();
    this.hand.cancelPendingDeals();
    this.resetArrangement(clearArrangementStorage);
    for (const card of [...this.hand.getCards()]) {
      this.hand.removeCard(card);
      this.sceneManager.scene.remove(card.mesh);
    }
    this.hand.setLifted([], true);
    this.playArea.clearTable();
    this.setActiveSeat(null);
    this.ui.setInMatch(false);
    this.trumpPlaced = false;
    this.syncHud();
    this.ui.hideBidPanel();
    this.ui.hideTrumpPanel();
    this.ui.setExposeVisible(false);
    this.ui.hideResult();
    this.ui.hideAbandonPanel();
    this.ui.hideTrickOutcome();
    this.ui.clearBidHistory();
    this.ui.setLeaveMatchVisible(false);
    this.renderScore();
    this.ui.hideLobby();
    this.ui.hideSearch();
    this.positionSeatLabels(); // hides them (seatNames reset)
  }

  // The chosen suit card leaves for the HUD as the panel closes. The HUD's mini
  // card stays empty until it lands.
  private chooseTrump(suit: Suit, cards: ReadonlyArray<{ suit: Suit; box: DOMRect }>) {
    if (!this.session || this.model.pendingRequest?.kind !== "trump") return;
    if (this.feel.enabled) {
      this.heldTrump = { placed: false, suit: null, exposed: false };
      this.feel.pickTrump(cards, suit, this.hud.trumpCard(), () => this.releaseTrump());
    }
    this.session.chooseTrump(suit);
  }

  private releaseTrump() {
    this.heldTrump = null;
    this.syncHud();
  }

  // Trump comes up for the whole table. The HUD keeps its face-down card until
  // the big one has flown over; with effects off it just says so and turns over.
  private announceTrump(suit: Suit, revealer: string | null, immediateDuration: number) {
    if (this.feel.enabled) {
      this.heldTrump = { placed: true, suit: null, exposed: false };
      this.syncHud();
      this.feel.revealTrump(suit, trumpRevealCaption(revealer), this.hud.trumpCard(), () =>
        this.releaseTrump()
      );
    } else {
      this.syncHud();
      this.ui.showTrumpReveal(suit, revealer, immediateDuration);
    }
  }

  // Plays a card from our hand by model id; used by the debug bridge.
  public playCardById(cardId: string): boolean {
    const card = this.model.hand.find((handCard) => handCard.id === cardId);
    if (!card || !this.session) return false;
    return this.session.playCard(card);
  }

  public legalCardIds(): string[] {
    return this.model.hand.filter((card) => isLegalPlay(this.model, card)).map((card) => card.id);
  }

  // visual state of the rendered hand, for the debug bridge and UI tests
  public handCardStates(): Array<{ id: string; dimmed: boolean }> {
    return this.hand.getCards().map((card) => ({
      id: (card.mesh.userData.modelId as string) ?? "",
      dimmed: card.isDimmed(),
    }));
  }

  // Screen-space position of a hand card; used by automated UI tests to drive
  // real pointer gestures.
  public cardScreenPosition(cardId: string): { x: number; y: number } | null {
    const card = this.hand.getCards().find((handCard) => handCard.mesh.userData.modelId === cardId);
    if (!card) return null;
    const projected = card.mesh.position.clone().project(this.sceneManager.camera);
    const canvas = this.sceneManager.domElement;
    return {
      x: ((projected.x + 1) / 2) * canvas.clientWidth,
      y: ((1 - projected.y) / 2) * canvas.clientHeight,
    };
  }

  // A page point where a tap picks this hand card, nearest its centre. In a
  // tight fan the next card covers the centre, so tests tap here instead. It is
  // in page coordinates, as taps are: Playwright can scroll the page to reach
  // a panel, and then the canvas no longer starts at the page's corner.
  public cardTapPoint(cardId: string): { x: number; y: number } | null {
    const card = this.hand.getCards().find((handCard) => handCard.mesh.userData.modelId === cardId);
    const centre = this.cardScreenPosition(cardId);
    if (!card || !centre) return null;
    const canvas = this.sceneManager.domElement;
    const rect = canvas.getBoundingClientRect();
    const bounds = objectScreenBounds(card.mesh, this.sceneManager.camera, canvas);
    const steps = 12;
    let best: { x: number; y: number; distance: number } | null = null;
    for (let i = 1; i < steps; i++) {
      for (let j = 1; j < steps; j++) {
        const x = bounds.left + ((bounds.right - bounds.left) * i) / steps;
        const y = bounds.top + ((bounds.bottom - bounds.top) * j) / steps;
        if (this.dragControls.cardAt(rect.left + x, rect.top + y) !== card) continue;
        const distance = Math.hypot(x - centre.x, y - centre.y);
        if (!best || distance < best.distance) best = { x, y, distance };
      }
    }
    return best && { x: rect.left + best.x, y: rect.top + best.y };
  }

  public playedCardScreenBounds() {
    return this.playArea.playedCardScreenBounds(this.sceneManager.domElement);
  }

  // Everything the dealer's cards must keep off: seat names, the score, the
  // status line, the corner buttons and any prompt that is up.
  private textKeepOut() {
    const ids = [
      "score-display", "contract", "status-line", "menu-button", "emote-button",
      "table-moment", "bid-panel", "trump-panel", "trick-outcome",
    ];
    const elements = [
      ...document.querySelectorAll<HTMLElement>("[id^=seat-label-]"),
      ...ids.map((id) => document.getElementById(id)),
    ];
    return elements
      .filter((element): element is HTMLElement => {
        if (!element || element.closest(".hidden")) return false;
        if (element.id === "status-line" && element.textContent?.trim() === "") return false;
        // the table's messages wait in the middle, unseen, until they are shown
        if (["table-moment", "trick-outcome"].includes(element.id) && !element.classList.contains("visible")) {
          return false;
        }
        const style = getComputedStyle(element);
        return style.display !== "none" && style.visibility !== "hidden";
      })
      .map((element) => element.getBoundingClientRect())
      .filter((rect) => rect.width > 0 && rect.height > 0);
  }

  public handCardScreenBounds() {
    return this.hand.cardScreenBounds(this.sceneManager.domElement);
  }

  // The on-screen outline of every card in play, moving or not, for tests
  // that keep text clear of the cards.
  public cardOutlines() {
    const canvas = this.sceneManager.domElement;
    const camera = this.sceneManager.camera;
    // The fan's shadow is a band under the hand that reads as part of it.
    const shadow = this.shadowCaster();
    return [
      ...this.hand.getCards().map((card) => ({
        kind: "hand" as const,
        id: (card.mesh.userData.modelId as string) ?? "",
        player: 0,
        moving: card.isMoving(),
        points: objectScreenHull(card.mesh, camera, canvas),
        shadow: shadow ? objectScreenHull(card.mesh, camera, canvas, shadow) : [],
      })),
      ...this.playArea.tableCards().map(({ card, player, collecting }) => ({
        kind: collecting ? ("collecting" as const) : ("played" as const),
        id: (card.mesh.userData.modelId as string) ?? "",
        player,
        moving: card.isMoving(),
        points: objectScreenHull(card.mesh, camera, canvas),
      })),
    ];
  }

  public update() {
    this.sceneManager.update();
  }

  public destroy() {
    if (this.mockFiber) {
      Effect.runFork(Fiber.interrupt(this.mockFiber));
      this.mockFiber = null;
    }
    this.endSession();
  }

  public getLighting(): Lighting {
    return this.lighting;
  }

  public getHand(): Hand {
    return this.hand;
  }

  public getTable(): Table {
    return this.table;
  }

  private loadTextures() {
    return Effect.tryPromise({
      try: () => this.zenTextures.waitForLoad(),
      catch: (error) => error,
    }).pipe(Effect.catchAll(() => Effect.void));
  }

  // Every way a player plays a card ends here: a drop on the table, a click or tap, and the keyboard.
  private tryPlayCard(card: Card): boolean {
    if (this.mockMode) {
      this.hand.removeCard(card);
      this.playArea.playCard(card, 0);
      return true;
    }
    const cardId = card.mesh.userData.modelId as string | undefined;
    const model = cardId ? this.model.hand.find((handCard) => handCard.id === cardId) : undefined;
    if (!model || !this.session) return false;
    return this.session.playCard(model);
  }

  public dispatch(action: GameAction) {
    const before = this.model;
    this.model = gameReducer(before, action);
    const fromTable = action._tag === "PhaseChanged" && action.phase === "idle" && before.roomName !== null;
    if (action._tag === "RoomLeft" || fromTable) this.announcer.clear();
    if (action._tag === "RequestCleared") this.announcer.answered();
    this.announcer.say(newsOf(action, before, this.model));
    this.renderAction(action);
    this.renderHandButtons();
    this.renderTableWords();
    if (action._tag === "RequestReceived") this.ui.focus.toHand();
    if (TABLE_ACTIONS.has(action._tag)) this.tableChanged();
  }

  private renderAction(action: GameAction) {
    // Keep Three.js motion in lockstep with the pacing values that guard
    // server-event presentation. This also responds to a live OS reduced
    // motion preference change without touching game state.
    this.playArea.setPacing(this.pacing.profile());
    switch (action._tag) {
      case "PhaseChanged":
        this.syncHud();
        if (action.phase === "connecting") this.ui.status("Connecting…");
        if (action.phase === "idle") {
          // only dead sessions dispatch idle (connect failure, server gone):
          // drop ours so the next screen's buttons build a fresh one. The
          // reducer has already wiped the model, so clear the scene to match.
          this.endSession();
          const back = storedActiveMatch() ? "match" : storedLobby() ? "lobby" : null;
          if (back) this.scheduleReturn();
          this.clearTableScene(back !== "match");
          if (back) {
            // our seat is still there — hold the player on a screen with no
            // create/join actions, and keep trying to get back to it
            this.ui.showWaiting(back);
          } else if (!this.ui.atHome()) {
            this.ui.showStartScreen();
          }
        }
        break;

      case "SearchStarted":
      case "SearchUpdated":
        if (this.model.search) {
          this.ui.showSearch(this.model.search, this.session?.displayName ?? "", this.session?.email ?? "");
        }
        break;

      case "SearchEnded":
        if (this.model.phase === "idle") {
          this.ui.hideSearch();
          this.ui.showStartScreen();
        }
        break;

      case "RoomEntered":
        this.returnTries = 0;
        // Play online seated us: no lobby, the deal is on its way
        if (this.model.online) this.ui.searchFound();
        else this.ui.updateLobby(this.model, this.session?.email ?? "");
        this.syncHud(); // the score has a circle for every point this table plays to
        break;

      case "MembersChanged":
        this.syncHud();
        // mid-match this is a seat replacement, not a lobby change
        if (this.model.phase === "lobby" && !this.model.online) {
          this.ui.updateLobby(this.model, this.session?.email ?? "");
        }
        break;

      case "RoomLeft":
        // tear down any in-progress game (aborted games land here mid-hand
        // or while the between-hands result panel is up)
        this.clearTableScene();
        this.ui.showStartScreen();
        break;

      case "NamesChanged":
        if (this.model.search) {
          this.ui.showSearch(this.model.search, this.session?.displayName ?? "", this.session?.email ?? "");
        } else if (this.model.phase === "lobby" && !this.model.online) {
          this.ui.updateLobby(this.model, this.session?.email ?? "");
        }
        this.renameSeats();
        break;

      case "SeatNamesSet":
        this.positionSeatLabels();
        break;

      case "HandDealt":
        this.ui.hideLobby();
        this.ui.hideSearch();
        this.ui.setInMatch(true);
        this.ui.clearStatus("Dealing…", "Starting…");
        // the status line is laid out for the table only now
        this.fitHandAboveStatus();
        this.layTrick();
        // a live table always offers a way out (not in ?mock=1 — no server)
        this.ui.setLeaveMatchVisible(this.session !== null);
        // our packet has landed: the face-down flight gives way to the cards
        this.dealerDeck.finishRound();
        // The server deals exactly two packets of four. The model already
        // owns all received cards; this only stages their arrival in the fan.
        const firstPacket = this.model.hand.length === action.cards.length;
        if (firstPacket) {
          this.resetArrangement();
          this.trumpRevealAnnounced = false;
          this.ui.clearBidHistory();
        }
        this.sound.deal(action.cards.length);
        const pacing = this.pacing.profile();
        const fullHand = this.model.hand.length === 8;
        const arrangementDelay = Math.max(
          pacing.dealCompleteMs,
          pacing.dealCardStaggerMs * Math.max(0, action.cards.length - 1) + 400
        );
        if (fullHand) this.dealOrderIds = this.model.hand.map((card) => card.id);
        this.hand.dealCards(
          action.cards.map((card) => this.createCard(card)),
          pacing.dealCardStaggerMs,
          fullHand ? () => this.enableArrangement() : undefined,
          arrangementDelay
        );
        this.ui.showTableMoment(
          "",
          firstPacket ? "First four cards" : "Final four cards",
          firstPacket ? "Read your opening hand" : "Your full hand is ready",
          this.pacing.profile().reducedMotion || !firstPacket ? 1_200 : 3_000,
          true
        );
        this.placeTableMessage(document.getElementById("table-moment"));
        this.renderLegality();
        break;

      case "CardPlayed":
        // Play has moved on: the deal's note gives way rather than lie over a card on its way.
        this.ui.hideDealMoment();
        this.sound.cardPlay();
        this.playCard(action.card, action.playerIndex);
        this.saveArrangement();
        if (action.playerIndex === 0 && this.playedForUs) {
          this.sayDoneForUs("A card was played for you");
        }
        break;

      case "ActivePlayerChanged":
        this.setActiveSeat(action.playerIndex);
        break;

      case "TrickScored":
        this.renderScore(this.pacing.profile().scoreLandingMs);
        break;

      case "BidPlaced": {
        this.sound.bidTick();
        const seal = this.ui.showBidEvent(action.playerIndex, action.bid);
        if (seal) this.feel.stampSeal(seal);
        if (action.playerIndex === 0 && this.playedForUs) {
          this.sayDoneForUs(action.bid === "pass" ? "You passed" : `You opened the bidding at ${action.bid}`);
        }
        break;
      }

      case "BidWon":
        this.ui.clearBidHistory();
        this.ui.status(`${this.seatName(action.playerIndex)} won the bid at ${action.bid}`, true);
        this.syncHud();
        this.feel.stampHud(this.hud.bidSeal());
        break;

      case "TrumpSet":
        this.trumpPlaced = true;
        this.syncHud();
        if (this.playedForUs && action.suit !== null && !action.exposed) {
          const suit = action.suit[0].toUpperCase() + action.suit.slice(1);
          this.sayDoneForUs(`${suit} ${suitGlyph(action.suit)} is trump, chosen for you`);
        }
        this.ui.setArrangeAvailable(this.arrangementAvailable, this.model.trumpSuit !== null);
        // Rejoin snapshots and older servers may establish an already
        // exposed trump without a live TrumpRevealed event.
        if (
          this.model.trumpExposed &&
          this.model.trumpSuit !== null &&
          !this.trumpRevealAnnounced
        ) {
          this.trumpRevealAnnounced = true;
          this.announceTrump(
            this.model.trumpSuit,
            null,
            this.pacing.profile().reducedMotion ? 1_200 : 3_000
          );
        }
        break;

      case "TrumpRevealed":
        this.trumpPlaced = true;
        this.sound.trumpReveal();
        this.ui.setArrangeAvailable(this.arrangementAvailable, this.model.trumpSuit !== null);
        if (!this.trumpRevealAnnounced) {
          this.trumpRevealAnnounced = true;
          this.announceTrump(
            action.suit,
            this.seatName(action.playerIndex),
            this.pacing.profile().reducedMotion ? 1_200 : 3_000
          );
        } else {
          this.syncHud();
        }
        break;

      case "RequestReceived":
        this.sound.yourTurn();
        this.playedForUs = false;
        this.clockSaid = false;
        switch (action.request.kind) {
          case "bid":
            this.ui.status(YOUR_BID);
            this.ui.showBidPanel(action.request.minBid, this.model.bidsPlaced === 0, this.bidHolder());
            this.placeTableMessage(document.querySelector<HTMLElement>("#table-moment.visible"));
            break;
          case "trump":
            this.ui.clearBidHistory(); // the auction is over: its calls leave the table
            this.ui.showTrumpPanel();
            this.placeTableMessage(document.querySelector<HTMLElement>("#table-moment.visible"));
            this.ui.status(CHOOSE_TRUMP);
            break;
          case "play":
            this.ui.yourTurn();
            this.ui.setExposeVisible(canExposeTrump(this.model));
            break;
        }
        this.showTurnClock();
        this.renderLegality();
        break;

      case "RequestCleared":
        // whatever we were being asked for has been answered
        this.setTurnDeadline(null);
        this.ui.clearStatus(YOUR_BID, CHOOSE_TRUMP, "Your turn");
        this.ui.hideBidPanel();
        this.ui.hideTrumpPanel();
        this.ui.setExposeVisible(false);
        this.dragControls.clearSelection();
        this.renderLegality();
        break;

      case "TrickEnded": {
        // The prior turn prompt can otherwise say "Your turn" while another
        // player is visibly taking the trick, which undermines the outcome.
        this.ui.status("");
        if (action.winner !== null) {
          const seat = this.seatName(action.winner);
          const taker = action.winner === 0 ? "You take" : `${seat} takes`;
          const ours = action.winner === 0 || action.winner === 2;
          this.ui.showTrickOutcome(taker, action.points, ours);
          this.placeTableMessage(document.getElementById("trick-outcome"), action.winner);
          this.feel.avatarReact(
            document.querySelector<HTMLElement>(`#seat-label-${action.winner} .player-avatar`)
          );
          // The outcome is read while the cards lie still, and has faded by the
          // time they gather: they never pass under it.
          if (this.outcomeTimer !== null) window.clearTimeout(this.outcomeTimer);
          const pacing = this.pacing.profile();
          this.outcomeTimer = window.setTimeout(() => {
            this.outcomeTimer = null;
            this.ui.hideTrickOutcome();
          }, Math.max(0, pacing.winnerRevealMs - (pacing.cardCollectMs > 0 ? 220 : 0)));
        }
        this.playArea.resolveTrick(action.winner, {
          onCollect: () => {
            if (action.winner !== null) this.sound.trickSweep();
          },
          onComplete: () => {
            this.renderScore(this.pacing.profile().scoreLandingMs);
            this.ui.hideTrickOutcome();
          },
        });
        break;
      }

      case "HandFinished":
        // the hand's card points are final; the panel waits for HandResult,
        // which carries the authoritative verdict and the match score
        this.renderScore();
        this.ui.hideBidPanel();
        this.ui.hideTrumpPanel();
        this.ui.setExposeVisible(false);
        // no turn broadcast follows the last trick, so the marker of the
        // hand's final player would keep pulsing through the result panel
        this.setActiveSeat(null);
        this.resetArrangement();
        break;

      case "HandResult": {
        // when a team has reached +target or busted at -target, match-over is
        // already in flight — its panel and fanfare replace the between-hands ones
        const decided = isMatchDecided(
          this.model.matchUs,
          this.model.matchThem,
          this.model.matchTarget
        );
        const results = this.model.handResults;
        const matchSwing = results.length === 0 ? 0 : results[results.length - 1];
        const moved =
          this.shownMatch.us !== this.model.matchUs || this.shownMatch.them !== this.model.matchThem;
        // The pips wait for the flying points; the numbers in the menu do not.
        if (!decided && moved && this.feel.enabled) this.heldMatch = { ...this.shownMatch };
        this.renderScore(this.pacing.profile().scoreLandingMs); // match HUD segment just changed
        const bidderOurs = action.bidder === 0 || action.bidder === 2;
        const handWon = bidderOurs ? action.made : !action.made;
        const copy = handResultCopy({
          bidderName: this.seatName(action.bidder),
          bid: action.bid,
          took: bidderOurs ? this.model.score : this.model.theirScore,
          made: action.made,
          delta: action.delta ?? bidderDelta(matchSwing, bidderOurs),
          bidderIsOurs: bidderOurs,
        });
        const showBetweenHands = () => {
          const humans = countHumanMembers(this.model.members);
          const winBonus = matchWinBonus(this.model.matchTarget, humans);
          const goal = matchGoalNote(
            this.model.matchUs,
            this.model.matchThem,
            this.model.matchTarget,
            winBonus
          );
          const note = `You ${scoreText(this.model.matchUs)} · Them ${scoreText(this.model.matchThem)} · ${goal}`;
          this.ui.setLeaveArmPrompt(
            this.model.matchTarget - this.model.matchUs === 1
              ? "1 from win — abandon?"
              : "abandon the match?"
          );
          this.sound.result(handWon);
          this.ui.status("");
          const parts = this.ui.showHandResult(
            copy,
            note,
            actingHostEmail(this.model.members) === (this.session?.email ?? ""),
            humans <= 1 ? 5 : 8
          );
          const team = bidderOurs ? "us" : "them";
          const land = () => {
            this.heldMatch = null;
            this.syncHud();
            if (moved) this.feel.popPip(this.hud.pipFor(team));
          };
          if (this.feel.enabled) {
            this.feel.handResult(parts, () => this.hud.pipFor(team), land);
          } else {
            land();
          }
        };
        this.clearDecidedFallback();
        if (decided) {
          // If an older server keeps the match running (e.g. without -target bust), fall back cleanly after 700ms.
          this.decidedFallbackTimer = window.setTimeout(() => {
            this.decidedFallbackTimer = null;
            if (this.model.phase === "hand-finished") showBetweenHands();
          }, 700);
          break;
        }
        showBetweenHands();
        break;
      }

      case "HandReset":
        // the next deal is landing: clear the table but keep the seats,
        // their name labels, and the match HUD
        this.clearDecidedFallback();
        this.feel.cancelAll();
        this.hand.cancelPendingDeals();
        this.dealerDeck.clear();
        this.trumpRevealAnnounced = false;
        this.resetArrangement();
        for (const card of [...this.hand.getCards()]) {
          this.hand.removeCard(card);
          this.sceneManager.scene.remove(card.mesh);
        }
        this.playArea.clearTable();
        this.setActiveSeat(null);
        this.ui.hideTrickOutcome();
        this.ui.clearBidHistory();
        this.hand.setLifted([], true);
        this.trumpPlaced = false;
        this.syncHud();
        this.ui.hideBidPanel();
        this.ui.hideTrumpPanel();
        this.ui.setExposeVisible(false);
        this.ui.hideResult();
        this.renderScore();
        break;

      case "MatchOver": {
        this.clearDecidedFallback();
        this.heldMatch = null;
        this.feel.cancelAll();
        this.playArea.clearTable();
        this.ui.hideTrickOutcome();
        this.renderScore();
        this.resetArrangement();
        this.sound.fanfare(action.winner === "us");
        this.ui.status("");
        // the match is decided — the panel's Back to home takes it from here
        this.ui.setLeaveMatchVisible(false);
        const rawName = (this.session?.displayName ?? "").trim().toLowerCase();
        const unnamed = rawName === "" || rawName === "player" || rawName === "guest";
        const humans = countHumanMembers(this.model.members);
        const { handsWon } = this.model;
        const pts =
          handsWon === null
            ? 0 // the server can't say, so neither do we; the standings below still have the total
            : matchPointsEarned(action.winner === "us", handsWon, this.model.matchTarget, humans);
        this.lastMatchEarnedPts = pts;
        const pointsLine = pts > 0 ? `+${pts} standings pts` : "";
        this.ui.setLeaveArmPrompt("abandon the match?");
        const won = action.winner === "us";
        this.ui.showMatchOver(
          action.us,
          action.them,
          won,
          this.model.matchTarget,
          unnamed,
          pointsLine
        );
        this.session?.requestStandings("week");
        if (won && this.feel.enabled) {
          this.sound.bigThump();
        }
        break;
      }

      case "SnapshotRestored": {
        // a reconnect: rebuild the whole scene from the restored model;
        // any pending request/result is re-dispatched right after and
        // brings its own panel back up
        this.returnTries = 0;
        this.playedForUs = false;
        this.setTurnDeadline(null);
        this.feel.cancelAll();
        this.ui.setInMatch(true);
        this.hand.setLifted([], true);
        this.hand.cancelPendingDeals();
        this.dealerDeck.clear();
        this.trumpRevealAnnounced = this.model.trumpExposed;
        this.resetArrangement(false);
        for (const card of [...this.hand.getCards()]) {
          this.hand.removeCard(card);
          this.sceneManager.scene.remove(card.mesh);
        }
        this.playArea.clearTable();
        this.setActiveSeat(null);
        this.ui.hideTrickOutcome();
        this.ui.hideLobby();
        this.ui.hideSearch();
        this.ui.hideWaiting();
        this.ui.hideBidPanel();
        this.ui.hideTrumpPanel();
        this.ui.setExposeVisible(false);
        this.ui.hideResult();
        this.ui.hideAbandonPanel();
        this.ui.clearBidHistory();
        this.model.hand.forEach((card) => this.hand.addCard(this.createCard(card)));
        for (const played of this.model.playedCards) {
          this.playCard(played.card, played.playerIndex);
        }
        this.renderScore();
        this.positionSeatLabels();
        this.ui.setLeaveMatchVisible(this.session !== null);
        if (this.model.phase === "playing" && this.model.hand.length > 0) {
          this.dealOrderIds = this.model.hand.map((card) => card.id);
          this.arrangementAvailable = true;
          this.restoreArrangement();
          this.ui.setArrangeAvailable(true, this.model.trumpSuit !== null);
          this.ui.setArranging(false);
          this.saveArrangement();
        }
        break;
      }
    }
  }

  // The dealer's shuffle, cut and packets, before our cards are shown. Only
  // live deals come here, so a rejoin never replays it. Returns how long the
  // session holds the cards back; nothing waits on a hidden page.
  private presentDeal(firstBidder: PlayerIndex, firstPacket: boolean): number {
    const pacing = this.pacing.profile();
    if (pacing.reducedMotion || document.hidden) {
      this.dealerDeck.clear();
      return 0;
    }
    if (!firstPacket) {
      return this.dealerDeck.dealRound(firstBidder, pacing.dealRoundMs) ? pacing.dealRoundMs : 0;
    }
    // the table comes up for the shuffle, not after it
    this.ui.hideLobby();
    this.ui.hideSearch();
    this.ui.setInMatch(true);
    this.ui.setLeaveMatchVisible(this.session !== null);
    this.sound.shuffle(pacing.shuffleMs / 1000);
    this.dealerDeck.shuffleAndDeal(firstBidder, pacing.shuffleMs, pacing.dealRoundMs);
    return pacing.shuffleMs + pacing.dealRoundMs;
  }

  private createCard(cardModel: CardModel) {
    const frontTexture = this.zenTextures.getCardTexture(cardModel.suit, cardModel.rank);
    const backTexture = this.zenTextures.getBackTexture();
    const card = new Card(cardModel.suit, cardModel.rank, frontTexture, backTexture);
    card.mesh.userData.modelId = cardModel.id;
    return card;
  }

  private sayDoneForUs(what: string) {
    this.playedForUs = false;
    this.ui.showTableMoment("", "Time's up", what, 2_600);
    this.say(`Time's up. ${what}.`);
    this.placeTableMessage(document.getElementById("table-moment"));
  }

  // The server bids, chooses the trump or plays a card for a player whose time runs out. Our own clock shows
  // in the last TURN_CLOCK_SECONDS of our turn, beside the words that say it's our turn.
  private setTurnDeadline(deadline: number | null) {
    this.turnDeadline = deadline;
    if (this.turnClockTick !== null) window.clearInterval(this.turnClockTick);
    this.turnClockTick = deadline === null ? null : window.setInterval(() => this.showTurnClock(), 250);
    this.showTurnClock();
  }

  private showTurnClock() {
    const asked = this.model.pendingRequest !== null;
    const left =
      this.turnDeadline === null ? null : Math.max(0, Math.ceil((this.turnDeadline - Date.now()) / 1000));
    const shown = asked && left !== null && left <= TURN_CLOCK_SECONDS;
    this.ui.setTurnClock(shown ? left : null);
    if (shown && left > 0 && !this.clockSaid) {
      this.clockSaid = true;
      this.announcer.sayNow(`${left} seconds left`);
    }
    if (left === 0 && this.turnClockTick !== null) {
      window.clearInterval(this.turnClockTick);
      this.turnClockTick = null;
    }
  }

  private playCard(cardModel: CardModel, playerIndex: PlayerIndex) {
    const card = this.findHandCard(cardModel) ?? this.createCard(cardModel);

    let arc: number | undefined;
    if (this.hand.getCards().includes(card)) {
      this.hand.removeCard(card);
    } else {
      const startPosition = this.startPositionForPlayer(playerIndex);
      card.setPosition(startPosition.x, startPosition.y, startPosition.z, true);
      this.sceneManager.scene.add(card.mesh);
      // It sets off from just clear of its player's name, so a low toss will do.
      if (playerIndex !== 0) arc = 0.15;
    }

    // Table cards use their own responsive scale; the hand can remain more
    // readable without making the bottom play collide with it.
    card.setDimmed(false);
    card.mesh.scale.setScalar(this.tableLayout.tableCardScale);
    this.playArea.playCard(card, playerIndex, arc);
  }

  // An opponent's card comes from their side of the table, but not from under
  // their ring: the DOM seat is drawn over the canvas, so a card leaving the
  // ring would slide out under the name. It starts on the line from the seat
  // to its lane, at the first point where the whole card is clear of the seat.
  private opponentCardStart(playerIndex: OpponentSeat): ScreenPoint {
    const seat = this.tableLayout.opponentSeats[playerIndex];
    const lane = this.tableLayout.playedCards[playerIndex];
    const label = document.getElementById(`seat-label-${playerIndex}`);
    if (!label) return seat;
    const parts = [...label.querySelectorAll<HTMLElement>(".seat-marker, .player-copy, .partner-tag")]
      .map((part) => part.getBoundingClientRect())
      .filter((rect) => rect.width > 0);
    const slot = this.playArea.slotScreenBounds(this.sceneManager.domElement, this.tableLayout.tableCardScale)[playerIndex];
    // a little larger than the card, for the shadow and the lift of the toss
    const halfWidth = ((slot.right - slot.left) / 2) * 1.1 + 4;
    const halfHeight = ((slot.bottom - slot.top) / 2) * 1.1 + 4;
    const steps = 40;
    for (let step = 0; step <= steps; step++) {
      const t = step / steps;
      const x = seat.x + (lane.x - seat.x) * t;
      const y = seat.y + (lane.y - seat.y) * t;
      const clear = parts.every(
        (rect) =>
          rect.right <= x - halfWidth ||
          rect.left >= x + halfWidth ||
          rect.bottom <= y - halfHeight ||
          rect.top >= y + halfHeight
      );
      if (clear) return { x, y };
    }
    return lane;
  }

  private findHandCard(cardModel: CardModel): Card | null {
    return this.hand.getCards().find((card) => card.mesh.userData.modelId === cardModel.id) ?? null;
  }

  private startPositionForPlayer(playerIndex: PlayerIndex) {
    const screen = playerIndex === 0
      ? this.tableLayout.handCenter
      : this.opponentCardStart(playerIndex);
    return screenPointOnPlane(
      screen,
      playerIndex === 0 ? 0.5 : 0.2,
      this.sceneManager.camera,
      this.tableLayout.viewport
    );
  }

  private renderScore(duration = 0) {
    const target = {
      score: this.model.score,
      theirScore: this.model.theirScore,
      tricks: this.model.tricks,
      theirTricks: this.model.theirTricks,
      matchUs: this.model.matchUs,
      matchThem: this.model.matchThem,
    };
    this.scoreTween?.stop();
    this.scoreTween = null;
    this.shownPoints = { us: target.score, them: target.theirScore };
    this.syncHud();

    if (duration === 0) {
      Object.assign(this.hudValues, target);
      this.writeScore();
      return;
    }

    this.scoreTween = new TWEEN.Tween(this.hudValues)
      .to(target, duration)
      .easing(TWEEN.Easing.Quadratic.Out)
      .onUpdate(() => this.writeScore())
      .onComplete(() => {
        Object.assign(this.hudValues, target);
        this.scoreTween = null;
        this.writeScore();
      })
      .start();
  }

  // The top bar, from the model, except for whatever is still on its way there.
  private syncHud() {
    const model = this.model;
    const match = this.heldMatch ?? { us: model.matchUs, them: model.matchThem };
    this.shownMatch = match;
    const bid = model.finalBid;
    this.hud.render({
      matchUs: match.us,
      matchThem: match.them,
      target: model.matchTarget,
      ourPoints: this.shownPoints.us,
      theirPoints: this.shownPoints.them,
      bid,
      bidder: model.bidWinner,
      bidderName: model.bidWinner === null ? null : this.seatName(model.bidWinner),
      trump: this.heldTrump ?? {
        placed:
          bid !== null &&
          (this.trumpPlaced ||
            model.phase === "playing" ||
            model.phase === "hand-finished" ||
            model.phase === "finished"),
        suit: model.trumpSuit,
        exposed: model.trumpExposed,
      },
    });
  }

  private writeScore() {
    if (this.scoreElement) {
      this.scoreElement.textContent = `${Math.round(this.hudValues.score)} — ${Math.round(this.hudValues.theirScore)}`;
    }
    if (this.tricksElement) {
      this.tricksElement.textContent = `${Math.round(this.hudValues.tricks)} — ${Math.round(this.hudValues.theirTricks)}`;
    }
    if (this.matchElement) {
      this.matchElement.textContent = `${Math.round(this.hudValues.matchUs)} — ${Math.round(this.hudValues.matchThem)}`;
    }
  }
}
