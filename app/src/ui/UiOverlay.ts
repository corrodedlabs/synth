import { GameModel, PlayerIndex, Suit } from "../game/GameModel";
import type { SearchState } from "../game/GameModel";
import type { ArrangementMode, ArrangementPreset } from "../game/CardArrangement";
import type { GamePacingProfile } from "../game/GamePacing";
import { savePlayerName } from "../game/GameSession";
import type { TableStatus } from "../game/GameSession";
import type { StandingsData, StandingsRow, StandingsWindow, TableState } from "../net/protocol";
import { lobbySeats, matchGoalNote, matchStandingsCard, scoreText, searchSeats, seatsNote, secondsShown, unavailableNote } from "./HudModel";
import type { HandResultCopy } from "./HudModel";
import { inSentence, limitName, monogram } from "./nameText";
import { memberDisplayName, playerProfile } from "./PlayerProfile";
import type { PlayerProfile } from "./PlayerProfile";
import { FocusKeeper } from "./FocusKeeper";
import { suitGlyph } from "./ScoreHud";

export { memberDisplayName } from "./PlayerProfile";

export interface UiCallbacks {
  readonly onCreate: (playerName: string, target: number) => void;
  // the big button: the server finds people searching now, bots fill the rest
  readonly onPlayOnline: (playerName: string) => void;
  readonly onCancelSearch: () => void;
  readonly onPlayBotsNow: () => void;
  readonly onJoinLink: (playerName: string, roomName: string) => void;
  readonly onEmote: (emote: string) => void;
  // Where the top of the player's fan is on screen, or null with no cards in hand.
  readonly fanTop: () => number | null;
  readonly onStandings: (playerName: string, window?: StandingsWindow) => void;
  readonly onStandingsClosed: () => void;
  readonly onClaimName: (playerName: string, openStandings: boolean) => void;
  readonly onAddBot: (seat?: number) => void;
  readonly onStartGame: () => void;
  readonly onLeave: () => void;
  readonly onKick: (member: string) => void;
  readonly onBid: (bid: number) => void;
  readonly onPass: () => void;
  readonly onTrump: (suit: Suit, cards: ReadonlyArray<{ suit: Suit; box: DOMRect }>) => void;
  readonly onExpose: () => void;
  readonly onNextHand: () => void;
  readonly onLeaveMatch: () => void;
  readonly onReplaceBot: () => void;
  readonly onEndMatch: () => void;
  readonly onGoHome: () => void;
  readonly onPlayAgain: () => void;
  readonly onCyclePacing: () => GamePacingProfile;
  readonly onToggleMotion: () => GamePacingProfile;
  readonly onArrangePreset: (preset: ArrangementPreset) => void;
  readonly onArrangeCustom: () => void;
  readonly onArrangeDone: () => void;
  // the button on a holding screen: leave, or call off, what we are waiting to get to
  readonly onStopWaiting: () => void;
  // for a screen reader
  readonly say: (text: string) => void;
  // the button of the card the keyboard goes to, while there are cards in hand
  readonly handTarget: () => HTMLElement | null;
  // puts down a card being moved by keyboard; false if there is none
  readonly releaseCard: () => boolean;
}

const YOUR_TURN = "Your turn";
export const YOUR_BID = "Your turn to bid";
export const CHOOSE_TRUMP = "You won the bid. Choose trump.";

// Holding screens, for while there is no table to show: on the way back after losing the connection or loading
// the page again, or on the way to a new table over a slow network.
const WAITING = {
  match: ["Connection lost", "Your match is still running — getting you back to the table…", "Abandon the match"],
  lobby: ["Connection lost", "Your seat is kept for a few minutes — getting you back to the table…", "Leave the table"],
  rejoin: ["Welcome back", "Getting you back to your match…", "Abandon the match"],
  return: ["Welcome back", "Getting you back to your table…", "Leave the table"],
  create: ["Connecting", "Opening your table…", "Cancel"],
  join: ["Connecting", "Joining the table…", "Cancel"],
} as const;

// Seconds before a deal the server will do itself that its countdown starts to show.
const DEAL_CLOCK_SECONDS = 10;
const HOST_DEALS = "waiting for the host to deal…";

// Something the player must know and answer before anything else, over the whole page.
export interface Notice {
  readonly id?: string; // to take this one down again, and no other
  readonly title: string;
  readonly text: string;
  readonly main: { readonly label: string; readonly run: () => void };
  readonly other?: { readonly label: string; readonly run: () => void };
  readonly offerApp?: boolean;
}

export const SEAT_NAMES = ["You", "Right", "Partner", "Left"] as const;
const SEAT_PLACES = ["here", "on your right", "opposite you", "on your left"] as const;

const MODE_KEY = "game28-match-length";
const MAX_BID = 28;
// Bids from here on win and lose twice the game points.
const BOLD_BID = 20;
const stakesWords = (bid: number) => (bid >= BOLD_BID ? "made plus 2, failed minus 2" : "made plus 1, failed minus 1");
// px between a seat's name and a prompt, and how far a call starts above its ring's middle.
const PROMPT_CLEARANCE = 4;
const SEAT_CALL_RISE = 21;
// px a prompt stops short of the top of the fan.
const FAN_CLEARANCE = 6;

function storedMode(): number {
  try {
    return localStorage.getItem(MODE_KEY) === "6" ? 6 : 2;
  } catch {
    return 2;
  }
}

// the emote vocabulary; ids must match the server's whitelist
export const EMOTES: Record<string, string> = {
  nice: "👍",
  ouch: "😖",
  wow: "😮",
  think: "🤔",
  laugh: "😂",
  fire: "🔥",
};

const EMOTE_WORDS: Record<string, string> = {
  nice: "thumbs up",
  ouch: "ouch",
  wow: "wow",
  think: "thinking",
  laugh: "laughing",
  fire: "fire",
};

const NAME_REFUSED = "Please pick another name";
const savedAs = (name: string) => `Saved as ${inSentence(name)} — you're on Standings!`;

export function createPlayerIdentity(
  profile: PlayerProfile,
  context: "lobby" | "table" = "lobby"
): HTMLElement {
  const identity = document.createElement("span");
  identity.className =
    `player-identity ${context}-player-identity ${profile.isBot ? "bot-player" : "human-player"}`;
  identity.style.setProperty("--avatar-accent", profile.accent);

  const avatar = document.createElement("span");
  avatar.className = "player-avatar";
  avatar.setAttribute("aria-hidden", "true");
  avatar.textContent = profile.avatar;

  const copy = document.createElement("span");
  copy.className = "player-copy";
  const name = document.createElement("span");
  name.className = "player-display-name";
  name.textContent = profile.displayName;
  copy.append(name);

  // Only the private-table lobby says which seats are bots, so the host can
  // add or remove them; at the table every player goes by name alone.
  if (profile.isBot && context === "lobby") {
    const botTag = document.createElement("span");
    botTag.className = "bot-tag";
    botTag.textContent = "BOT";
    copy.append(botTag);
  }

  if (context === "table") {
    const marker = document.createElement("span");
    marker.className = "seat-marker";
    marker.append(avatar);
    identity.append(marker, copy);
  } else {
    identity.append(avatar, copy);
  }
  return identity;
}

export class UiOverlay {
  private startScreen = element("start-screen");
  private nameRefused = false;
  private playerNameInput = element("player-name") as HTMLInputElement;
  private nameError = element("name-error");
  private homeChoices = element("home-choices");
  private friendsSetup = element("friends-setup");
  private searchPanel = element("search-panel");
  private searchTitle = element("search-title");
  private searchFoundLine = element("search-found");
  private searchSeatList = element("search-seats");
  private searchSeconds = element("search-seconds");
  private searchNote = element("search-note");
  private searchBotsNow = element("search-bots-now") as HTMLButtonElement;
  private searchCancel = element("search-cancel") as HTMLButtonElement;
  private lobbyPanel = element("lobby-panel");
  private lobbyTitle = element("lobby-title");
  private lobbySubtitle = element("lobby-subtitle");
  private seatList = element("seat-list");
  private addBotButton = element("add-bot") as HTMLButtonElement;
  private startGameButton = element("start-game") as HTMLButtonElement;
  private leaveTableButton = element("leave-table") as HTMLButtonElement;
  private lobbyHint = element("lobby-hint");
  private statusLine = element("status-line");
  // The start screen scrolls, so its message goes under its buttons rather than in the bar at the foot.
  private startStatus = element("start-status");
  private trickOutcome = element("trick-outcome");
  private tableMoment = element("table-moment");
  private tableMomentSymbol = element("table-moment-symbol");
  private tableMomentTitle = element("table-moment-title");
  private tableMomentDetail = element("table-moment-detail");
  private tableMomentHint = element("table-moment-hint");
  private bidPanel = element("bid-panel");
  private bidMatch = element("bid-match");
  private bidLabel = element("bid-label");
  private bidRaise = element("bid-raise") as HTMLButtonElement;
  private bidPass = element("bid-pass") as HTMLButtonElement;
  private bidStakes = element("bid-stakes");
  // A touch picked a bid that a second touch on it confirms: the stakes line says so.
  private bidConfirmHint = false;
  // The bid picked, what the last press came from, and whether this prompt has been answered.
  private chosenBid = 16;
  private bidPointer = "";
  private bidAnswered = false;
  private trumpPanel = element("trump-panel");
  private exposeButton = element("expose-button") as HTMLButtonElement;
  private resultPanel = element("result-panel");
  private kintsugiHero = element("kintsugi-hero");
  private kintsugiFx = element("kintsugi-fx") as HTMLCanvasElement;
  private kintsugiEnsoRaf: number | null = null;
  private kintsugiFxRaf: number | null = null;
  private resultTitle = element("result-title");
  private resultDetail = element("result-detail");
  private resultDelta = element("result-delta");
  private resultPts = element("result-pts");
  private resultStandings = element("result-standings");
  private resultHands = element("result-hands");
  private resultClaim = element("result-claim") as HTMLFormElement;
  private resultClaimInput = element("result-claim-input") as HTMLInputElement;
  private resultClaimSaved = element("result-claim-saved");
  private nextHandButton = element("next-hand") as HTMLButtonElement;
  private playHintEl = element("play-hint");
  private resultWait = element("result-wait");
  private matchActions = element("match-actions");
  private playAgainButton = element("play-again") as HTMLButtonElement;
  private goHomeButton = element("go-home") as HTMLButtonElement;
  private leaveMatchButton = element("leave-match") as HTMLButtonElement;
  private speedButton = element("speed-button") as HTMLButtonElement;
  private joinLinkButton = element("join-link") as HTMLButtonElement;
  private joinNote = element("join-note");
  private shareInviteButton = element("share-invite") as HTMLButtonElement;
  private shareWhatsAppButton = element("share-whatsapp") as HTMLButtonElement;
  private emoteButton = element("emote-button") as HTMLButtonElement;
  private emoteStrip = element("emote-strip");
  private emoteBubbles = new Map<number, HTMLElement>();
  private arrangeButton = element("arrange-button") as HTMLButtonElement;
  private arrangePanel = element("arrange-panel");
  private arrangeTrumpButton = element("arrange-trump") as HTMLButtonElement;
  private abandonPanel = element("abandon-panel");
  private abandonText = element("abandon-text");
  private reconnectPanel = element("reconnect-panel");
  private saidWaiting: string | null = null;
  private noticeLayer = element("notice");
  private notice: Notice | null = null;
  private leaderboardPanel = element("leaderboard-panel");
  private leaderboardList = element("leaderboard-list");
  private standingsTabs = element("standings-tabs");
  private standingsYou = element("standings-you");
  private standingsWindow: StandingsWindow = "week";
  private uiLayer = element("ui-layer");
  private menuButton = element("menu-button") as HTMLButtonElement;
  private menuPanel = element("menu-panel");
  private motionButton = element("motion-button") as HTMLButtonElement;
  private homeAvatar = element("home-avatar");
  private homeFan = element("home-fan");
  private resultSeal = element("result-seal");
  private resultNote = element("result-note");
  private resultTeam = element("result-team");
  private bidChips = element("bid-chips");
  private lobbyControls = element("lobby-controls");
  private scoreDisplay = element("score-display");
  private selectedTarget = storedMode();
  // The search's countdown: what the server last said, and when it said it.
  private searchClock: { secondsLeft: number; at: number } | null = null;
  private searchTimer: number | null = null;
  private botAsked = false;
  private seatedMembers: ReadonlySet<string> = new Set();
  private statusTimer: number | null = null;
  private tableMomentTimer: number | null = null;
  private leaveArmTimer: number | null = null;
  private leaveArmPrompt = "abandon the match?";
  private playHintTimer: number | null = null;
  private autoDealTimer: number | null = null;
  private autoDealAt: number | null = null; // when we deal by ourselves, as the host
  private dealDeadline: number | null = null; // when the server does, whoever the host is
  private shareResetTimer: number | null = null;
  private joinTarget: string | null = null;
  private currentRoomName: string | null = null;
  readonly focus: FocusKeeper;

  constructor(private callbacks: UiCallbacks) {
    this.focus = new FocusKeeper(callbacks.handTarget, () => this.escape());
    document.addEventListener("keydown", () => {
      if (this.tableMoment.classList.contains("dismissible")) this.hideTableMoment();
    });
    // The opening-hand cue should be easy to read, without making the player
    // wait for it before bidding. Let their next tap/click dismiss it and
    // continue to the control they intended to use.
    document.addEventListener("pointerdown", () => {
      if (this.tableMoment.classList.contains("dismissible")) this.hideTableMoment();
    });
    // Next frame: the seats move to their new places in a listener of their own.
    window.addEventListener("resize", () =>
      requestAnimationFrame(() => {
        this.makeRoomForPrompt();
        this.keepOffCards();
      })
    );

    // Play online: the search screen comes up at once, and the server fills it in.
    element("play-online").addEventListener("click", () => {
      if (!this.requirePlayerName()) return;
      this.hide(this.startScreen);
      callbacks.onPlayOnline(this.playerNameInput.value);
    });
    this.searchBotsNow.addEventListener("click", () => {
      // one press is enough: the match starting is the answer
      this.searchBotsNow.disabled = true;
      this.searchBotsNow.textContent = "Starting…";
      callbacks.onPlayBotsNow();
    });
    this.searchCancel.addEventListener("click", () => callbacks.onCancelSearch());
    // Play with friends first asks how long the match runs, then opens a table to invite them to.
    element("friends-button").addEventListener("click", () => {
      if (!this.requirePlayerName()) return;
      this.showFriendsSetup(true);
    });
    element("friends-back").addEventListener("click", () => this.showFriendsSetup(false));
    element("create-button").addEventListener("click", () => {
      if (!this.requirePlayerName()) return;
      this.hide(this.startScreen);
      callbacks.onCreate(this.playerNameInput.value, this.selectedTarget);
    });
    for (const card of document.querySelectorAll<HTMLButtonElement>(".mode-card")) {
      card.addEventListener("click", () => {
        this.selectMode(Number(card.dataset.target));
      });
    }
    this.selectMode(this.selectedTarget);
    limitName(this.playerNameInput);
    limitName(this.resultClaimInput);
    this.playerNameInput.addEventListener("input", () => {
      this.refreshHomeAvatar();
      if (this.playerNameInput.value.trim()) {
        this.clearNameError();
        savePlayerName(this.playerNameInput.value);
      }
    });
    this.addBotButton.addEventListener("click", () => this.seatBot(this.addBotButton));
    this.startGameButton.addEventListener("click", () => callbacks.onStartGame());
    this.leaveTableButton.addEventListener("click", () => callbacks.onLeave());

    this.bidPass.addEventListener("click", () => this.answerBid("pass"));
    // A mouse click or a key bids at once. A touch picks the bid first, and a second touch on it bids it:
    // a slip of the thumb can't bid 28. The lowest bid starts picked, so it is one touch.
    this.bidChips.addEventListener("pointerdown", (event) => (this.bidPointer = event.pointerType));
    this.bidChips.addEventListener("click", (event) => {
      const chip = (event.target as HTMLElement).closest<HTMLButtonElement>("[data-bid]");
      const bid = Number(chip?.dataset.bid);
      if (!chip || Number.isNaN(bid)) return;
      const touched = event.detail > 0 && this.bidPointer !== "mouse";
      this.bidPointer = "";
      if (touched && bid !== this.chosenBid) this.chooseBid(bid, true);
      else this.answerBid(bid);
    });
    this.bidChips.addEventListener("pointerover", (event) => {
      if (event.pointerType !== "mouse") return;
      const chip = (event.target as HTMLElement).closest<HTMLElement>("[data-bid]");
      if (chip) this.showChosenBid(Number(chip.dataset.bid));
    });
    this.bidChips.addEventListener("pointerleave", () => this.showChosenBid(this.chosenBid));
    // The arrow keys walk the scale; Enter or Space bids.
    this.bidChips.addEventListener("keydown", (event) => {
      const chips = [...this.bidChips.querySelectorAll<HTMLButtonElement>("[data-bid]")];
      const at = chips.indexOf(document.activeElement as HTMLButtonElement);
      const step = { ArrowLeft: -1, ArrowDown: -1, ArrowRight: 1, ArrowUp: 1 }[event.key];
      const to = event.key === "Home" ? 0 : event.key === "End" ? chips.length - 1 : step === undefined ? -1 : at + step;
      if (to < 0 || to >= chips.length || at < 0 && step !== undefined) return;
      event.preventDefault();
      chips[to].focus();
      this.chooseBid(Number(chips[to].dataset.bid));
    });

    const suitCards = this.trumpPanel.querySelectorAll<HTMLButtonElement>("[data-suit]");
    suitCards.forEach((button) => {
      button.addEventListener("click", () => {
        // measured before the panel goes away, so the cards can leave from there
        const cards = [...suitCards].map((card) => ({
          suit: card.dataset.suit as Suit,
          box: card.getBoundingClientRect(),
        }));
        callbacks.onTrump(button.dataset.suit as Suit, cards);
      });
    });

    this.exposeButton.addEventListener("click", () => callbacks.onExpose());
    this.nextHandButton.addEventListener("click", () => this.triggerNextHand());
    this.playAgainButton.addEventListener("click", () => callbacks.onPlayAgain());
    this.goHomeButton.addEventListener("click", () => callbacks.onGoHome());

    // leaving abandons the match for all four seats, so the first click
    // only arms the button; a second within a few seconds confirms
    this.leaveMatchButton.addEventListener("click", () => {
      if (!this.leaveMatchButton.classList.contains("armed")) {
        this.leaveMatchButton.classList.add("armed");
        this.leaveMatchButton.textContent = this.leaveArmPrompt;
        // time to hear it, for those who can't see it
        const seconds = this.focus.active ? 10 : 4;
        callbacks.say(`${this.leaveArmPrompt} Press again to leave.`);
        this.leaveArmTimer = window.setTimeout(() => this.disarmLeaveMatch(), seconds * 1000);
        return;
      }
      this.disarmLeaveMatch();
      callbacks.onLeaveMatch();
    });

    // how-to-play overlay is pure UI — no game state involved
    const helpPanel = element("help-panel");
    element("help-button").addEventListener("click", () => this.show(helpPanel));
    element("menu-help").addEventListener("click", () => {
      this.closePopovers();
      this.show(helpPanel);
    });
    element("help-close").addEventListener("click", () => this.hide(helpPanel));

    // the standings: ask the server, the panel opens when rows arrive
    element("standings-button").addEventListener("click", () => {
      this.setStandingsTab("week");
      this.hide(this.standingsYou);
      this.leaderboardList.classList.remove("loading");
      this.leaderboardList.innerHTML = `<li class="leaderboard-empty">fetching…</li>`;
      this.show(this.leaderboardPanel);
      callbacks.onStandings(this.playerNameInput.value, "week");
    });
    this.standingsTabs.addEventListener("click", (event) => {
      const button = (event.target as HTMLElement | null)?.closest<HTMLButtonElement>(".standings-tab");
      const next = button?.dataset.window;
      if ((next !== "week" && next !== "all") || next === this.standingsWindow) return;
      this.setStandingsTab(next);
      this.leaderboardList.classList.add("loading");
      callbacks.onStandings(this.playerNameInput.value, next);
    });
    this.resultClaim.addEventListener("submit", (event) => {
      event.preventDefault();
      const claimed = this.resultClaimInput.value.trim();
      const low = claimed.toLowerCase();
      if (!claimed || low === "player" || low === "guest") return;
      this.playerNameInput.value = claimed;
      this.refreshHomeAvatar();
      this.hide(this.resultClaim);
      this.resultClaimSaved.textContent = savedAs(claimed);
      this.show(this.resultClaimSaved);
      callbacks.onClaimName(claimed, false);
    });
    element("leaderboard-close").addEventListener("click", () => {
      this.hide(this.leaderboardPanel);
      callbacks.onStandingsClosed();
    });

    // an invite link's one-tap entry into the named table; the offer is
    // one-shot so a failed join (or a later return to the start screen)
    // falls back to the ordinary create/browse actions
    this.joinLinkButton.addEventListener("click", () => {
      const target = this.joinTarget;
      if (target === null) return;
      if (!this.requirePlayerName()) return;
      this.setJoinTarget(null);
      this.hide(this.startScreen);
      callbacks.onJoinLink(this.playerNameInput.value, target);
    });

    // WhatsApp is where tables of 28 get filled: a message with the invite link, ready to send.
    this.shareWhatsAppButton.addEventListener("click", () => {
      if (this.currentRoomName === null) return;
      window.open(whatsAppInvite(this.currentRoomName), "_blank", "noopener");
    });

    this.shareInviteButton.addEventListener("click", () => {
      if (this.currentRoomName === null) return;
      const room = this.currentRoomName;
      const link = inviteLink(room);
      if (navigator.share) {
        navigator.share({
          title: "28 — join my table",
          text: `Join my 28 table "${room}"`,
          url: link,
        }).then(
          () => this.flashShared("shared ✓"),
          (error) => {
            // dismissing the share sheet is not a failure
            if ((error as DOMException | null)?.name !== "AbortError") this.copyLink(link);
          }
        );
      } else {
        this.copyLink(link);
      }
    });

    this.menuButton.addEventListener("click", () => this.togglePopover(this.menuPanel, this.menuButton));
    this.emoteButton.addEventListener("click", () => this.togglePopover(this.emoteStrip, this.emoteButton));
    this.arrangeButton.addEventListener("click", () => {
      if (this.arrangeButton.classList.contains("active")) {
        callbacks.onArrangeDone();
        return;
      }
      this.togglePopover(this.arrangePanel, this.arrangeButton);
    });
    this.arrangePanel
      .querySelectorAll<HTMLButtonElement>("[data-arrangement-preset]")
      .forEach((button) => {
        button.addEventListener("click", () => {
          this.hide(this.arrangePanel);
          this.arrangeButton.setAttribute("aria-expanded", "false");
          callbacks.onArrangePreset(button.dataset.arrangementPreset as ArrangementPreset);
        });
      });
    element("arrange-custom").addEventListener("click", () => {
      this.hide(this.arrangePanel);
      this.arrangeButton.setAttribute("aria-expanded", "false");
      callbacks.onArrangeCustom();
    });
    // A tap anywhere else closes whatever is folded out. Custom mode is
    // deliberately sticky until Done, so an ordinary card gesture cannot escape
    // into play: its panel is already closed and this leaves the mode alone.
    document.addEventListener("pointerdown", (event) => {
      const target = event.target as HTMLElement | null;
      const popover =
        "#menu-button, #menu-panel, #emote-button, #emote-strip, #arrange-button, #arrange-panel";
      if (!target?.closest?.(popover)) this.closePopovers();
    });
    element("replace-bot").addEventListener("click", () => {
      this.hideAbandonPanel();
      this.status("Calling in a bot…");
      callbacks.onReplaceBot();
    });
    element("end-match").addEventListener("click", () => {
      this.hideAbandonPanel();
      callbacks.onEndMatch();
    });
    element("reconnect-abandon").addEventListener("click", () => {
      this.hideWaiting();
      callbacks.onStopWaiting();
    });
    for (const [id, action] of [["notice-main", "main"], ["notice-other", "other"]] as const) {
      element(id).addEventListener("click", () => {
        const { notice } = this;
        this.hideNotice();
        notice?.[action]?.run();
      });
    }
    this.speedButton.addEventListener("click", () => this.setPacing(callbacks.onCyclePacing()));
    this.motionButton.addEventListener("click", () => this.setPacing(callbacks.onToggleMotion()));
    for (const [id, glyph] of Object.entries(EMOTES)) {
      const button = document.createElement("button");
      button.type = "button";
      button.textContent = glyph;
      button.setAttribute("aria-label", EMOTE_WORDS[id] ?? id);
      button.dataset.emote = id;
      button.addEventListener("click", () => {
        this.closePopovers();
        callbacks.onEmote(id);
      });
      this.emoteStrip.append(button);
    }
    this.refreshHomeAvatar();
  }

  private togglePopover(panel: HTMLElement, trigger: HTMLElement) {
    const opening = panel.classList.contains("hidden");
    this.closePopovers();
    if (!opening) return;
    this.show(panel);
    trigger.setAttribute("aria-expanded", "true");
  }

  // Escape closes what is on top, if it can be closed.
  private escape() {
    const showing = (id: string) => !element(id).classList.contains("hidden");
    if (!this.noticeLayer.classList.contains("hidden")) return;
    if (showing("help-panel")) return element("help-close").click();
    if (showing("leaderboard-panel")) return element("leaderboard-close").click();
    if ([this.menuPanel, this.emoteStrip, this.arrangePanel].some((panel) => !panel.classList.contains("hidden"))) {
      this.disarmLeaveMatch();
      return this.closePopovers();
    }
    if (this.callbacks.releaseCard()) return;
    if (this.arrangeButton.classList.contains("active")) return this.callbacks.onArrangeDone();
    if (!this.startScreen.classList.contains("hidden") && showing("friends-setup")) this.showFriendsSetup(false);
  }

  closePopovers() {
    this.hide(this.menuPanel);
    this.hide(this.emoteStrip);
    this.hide(this.arrangePanel);
    this.menuButton.setAttribute("aria-expanded", "false");
    this.emoteButton.setAttribute("aria-expanded", "false");
    this.arrangeButton.setAttribute("aria-expanded", "false");
  }

  private selectMode(target: number) {
    this.selectedTarget = target === 6 ? 6 : 2;
    document.querySelectorAll<HTMLButtonElement>(".mode-card").forEach((card) => {
      card.setAttribute("aria-pressed", String(Number(card.dataset.target) === this.selectedTarget));
    });
    try {
      localStorage.setItem(MODE_KEY, String(this.selectedTarget));
    } catch {
      // the choice just won't be remembered next time
    }
  }

  // Your seat at the home table wears your initial as soon as you type it.
  refreshHomeAvatar() {
    this.homeAvatar.textContent = monogram(this.playerNameInput.value);
  }

  // The server's word on the name we gave: as others see it, or "" when it can't be shown.
  nameAnswered(name: string, typed: string) {
    this.nameRefused = name === "" && !/^(player|guest)?$/i.test(typed);
    if (this.resultClaimSaved.classList.contains("hidden")) return;
    if (name) this.resultClaimSaved.textContent = savedAs(name);
    else {
      this.hide(this.resultClaimSaved);
      this.resultClaimInput.value = "";
      this.resultClaimInput.placeholder = NAME_REFUSED;
      this.show(this.resultClaim);
    }
  }

  currentPlayerName(): string {
    return this.playerNameInput.value.trim();
  }

  private clearNameError() {
    this.playerNameInput.removeAttribute("aria-invalid");
    this.playerNameInput.classList.remove("invalid");
    this.hide(this.nameError);
  }

  private requirePlayerName(): boolean {
    if (this.playerNameInput.value.trim().length > 0) {
      this.clearNameError();
      savePlayerName(this.playerNameInput.value);
      return true;
    }
    this.playerNameInput.classList.add("invalid");
    this.playerNameInput.setAttribute("aria-invalid", "true");
    this.show(this.nameError);
    this.playerNameInput.focus();
    return false;
  }

  // Lays out the small fan on the home table. The art is painted later, when
  // it has loaded; until then the cards simply lie face down.
  setHomeFan(faces: readonly HTMLCanvasElement[]) {
    const middle = (faces.length - 1) / 2;
    this.homeFan.replaceChildren(
      ...faces.map((face, index) => {
        const offset = index - middle;
        face.className = "fan-card";
        face.style.transform =
          `translate(${offset * 30}px, ${Math.abs(offset) * 4}px) rotate(${offset * 9}deg)`;
        return face;
      })
    );
  }

  // The start screen's two ways in, or the friends table's length and its open button.
  private showFriendsSetup(open: boolean, focus = true) {
    this.homeChoices.classList.toggle("hidden", open);
    this.friendsSetup.classList.toggle("hidden", !open);
    if (focus) element(open ? "create-button" : "friends-button").focus({ preventScroll: true });
  }

  // The search screen, as the server last described the group. The seconds
  // count down here between its messages, and nowhere else.
  showSearch(search: SearchState, selfName: string, selfEmail: string) {
    this.hide(this.startScreen);
    this.hide(this.lobbyPanel);
    const selfNames = [selfName.trim() || "You", memberDisplayName(selfEmail)];
    const seats = searchSeats(search.found, search.names, selfNames, search.members, selfEmail);
    const fresh = this.searchPanel.classList.contains("hidden");
    if (fresh) {
      this.searchBotsNow.disabled = false;
      this.searchBotsNow.textContent = "Start now";
      this.searchCancel.disabled = false;
      this.searchTitle.textContent = "Finding players";
      this.searchPanel.classList.remove("found");
    }
    const previous = new Set(
      [...this.searchSeatList.querySelectorAll<HTMLElement>("[data-name]")].map((seat) => seat.dataset.name)
    );
    this.searchSeatList.replaceChildren(
      ...seats.map((seat) => {
        const item = document.createElement("li");
        item.className = `seat-view-${seat.view}`;
        if (seat.name === null) {
          item.classList.add("empty-seat");
          const ring = document.createElement("span");
          ring.className = "empty-ring";
          item.append(ring, "searching…");
          return item;
        }
        const identity = document.createElement("span");
        identity.className = "search-identity";
        // the colour they will have at the table, which comes from their id
        const id = seat.member ?? (seat.self ? selfEmail : null);
        if (id !== null) identity.style.setProperty("--avatar-accent", playerProfile(id).accent);
        const avatar = document.createElement("span");
        avatar.className = "player-avatar";
        avatar.setAttribute("aria-hidden", "true");
        avatar.textContent = monogram(seat.name) || "?";
        const name = document.createElement("span");
        name.className = "player-display-name";
        name.textContent = seat.name;
        identity.append(avatar, name);
        item.dataset.name = seat.name;
        // a newcomer sits down; anyone already here stays still on a redraw
        if (!seat.self && !previous.has(seat.name)) identity.classList.add("just-seated");
        item.append(identity);
        if (seat.self) {
          const label = document.createElement("span");
          label.className = "seat-label";
          label.textContent = "you";
          item.append(label);
        }
        return item;
      })
    );
    const humans = Math.max(1, Math.min(4, search.found));
    const found = humans === 1 ? "Looking for players online" : `${humans} of 4 players found`;
    // written only when it changes, since that is when it is read out
    if (this.searchFoundLine.textContent !== found) this.searchFoundLine.textContent = found;
    this.searchClock =
      search.secondsLeft === null ? null : { secondsLeft: search.secondsLeft, at: performance.now() };
    this.tickSearch();
    if (this.searchTimer === null) {
      this.searchTimer = window.setInterval(() => this.tickSearch(), 250);
    }
    this.show(this.searchPanel);
  }

  private tickSearch() {
    if (this.searchPanel.classList.contains("found")) return;
    if (this.searchClock === null) {
      this.searchSeconds.textContent = "";
      this.searchNote.textContent = "asking the server…";
      return;
    }
    const left = secondsShown(this.searchClock.secondsLeft, performance.now() - this.searchClock.at);
    this.searchSeconds.textContent = left > 0 ? String(left) : "";
    this.searchNote.textContent =
      left > 0 ? `second${left === 1 ? "" : "s"} until your table is full` : "taking seats…";
  }

  // The group is made and the server is dealing: nothing left to press.
  searchFound() {
    this.hideWaiting();
    if (this.searchPanel.classList.contains("hidden")) return;
    this.searchPanel.classList.add("found");
    this.searchTitle.textContent = "Table ready";
    this.searchSeconds.textContent = "";
    this.searchNote.textContent = "dealing…";
    this.searchBotsNow.disabled = true;
    this.searchCancel.disabled = true;
  }

  hideSearch() {
    if (this.searchTimer !== null) {
      window.clearInterval(this.searchTimer);
      this.searchTimer = null;
    }
    this.searchClock = null;
    this.hide(this.searchPanel);
    this.searchPanel.classList.remove("found");
    this.searchSeatList.replaceChildren();
  }

  // Desktop fallback where no native share sheet exists: clipboard, with the
  // prompt as a last resort.
  private copyLink(link: string) {
    // optional chaining alone would silently skip BOTH branches when the
    // clipboard API is missing (http on a LAN, some webviews)
    if (navigator.clipboard?.writeText) {
      navigator.clipboard.writeText(link).then(
        () => this.flashShared("copied ✓"),
        () => window.prompt("Copy this invite link:", link)
      );
    } else {
      window.prompt("Copy this invite link:", link);
    }
  }

  private flashShared(feedback: string) {
    if (this.shareResetTimer !== null) window.clearTimeout(this.shareResetTimer);
    this.shareInviteButton.textContent = feedback;
    this.shareResetTimer = window.setTimeout(() => {
      this.shareInviteButton.textContent = "share invite link";
      this.shareResetTimer = null;
    }, 2000);
  }

  // The start screen collapses to a single "join this table" action when the
  // page was opened from an invite link; the usual actions stay underneath.
  // While the table is being asked about the button waits; a table that can
  // be joined says how full it is, and one that can't says why in its place.
  // A status of null (the server didn't say) offers the join as it always did.
  setJoinTarget(roomName: string | null, status: TableStatus | "checking" | null = null) {
    this.joinTarget = roomName;
    this.joinNote.classList.remove("unavailable");
    if (roomName === null) {
      this.hide(this.joinLinkButton);
      this.hide(this.joinNote);
      return;
    }
    const checking = status === "checking";
    this.joinLinkButton.disabled = checking;
    this.joinLinkButton.textContent = checking ? `Finding “${roomName}”…` : `Join “${roomName}”`;
    this.show(this.joinLinkButton);
    if (status !== null && status !== "checking" && status.state === "open") {
      this.joinNote.textContent = seatsNote(status.seated);
      this.show(this.joinNote);
    } else {
      this.hide(this.joinNote);
    }
  }

  // The link's table can't be joined: no button, only the reason, above the usual ways to play.
  showTableUnavailable(roomName: string, state: TableState) {
    this.joinTarget = null;
    this.hide(this.joinLinkButton);
    this.joinNote.textContent = unavailableNote(roomName, state);
    this.joinNote.classList.add("unavailable");
    this.show(this.joinNote);
  }

  // The start screen shows a join note only while it belongs to the link just opened.
  clearJoinNote() {
    if (this.joinTarget === null) this.hide(this.joinNote);
  }

  // An emote bubble that pops near a seat and drifts away. A seat shows one at a time: a new one takes the
  // old one's place rather than landing on it.
  showEmoteAt(seat: number, x: number, y: number, emote: string) {
    const glyph = EMOTES[emote];
    if (!glyph) return;
    const bubble = document.createElement("div");
    bubble.className = "emote-bubble";
    bubble.setAttribute("aria-hidden", "true");
    bubble.dataset.emote = emote;
    bubble.textContent = glyph;
    bubble.style.left = `${x}px`;
    bubble.style.top = `${y}px`;
    this.emoteBubbles.get(seat)?.remove();
    this.emoteBubbles.set(seat, bubble);
    this.uiLayer.append(bubble);
    window.setTimeout(() => bubble.remove(), 2400);
  }

  showStartScreen() {
    this.hide(this.lobbyPanel);
    this.hideWaiting();
    this.hideSearch();
    this.showFriendsSetup(false, false);
    this.refreshHomeAvatar();
    this.clearJoinNote();
    this.show(this.startScreen);
  }

  // A holding screen, deliberately NOT the start screen, whose create and join actions could fork a second game
  // under the same identity. It fades in, so a connection that is quick shows nothing.
  showWaiting(what: keyof typeof WAITING) {
    this.hide(this.startScreen);
    this.hide(this.lobbyPanel);
    this.hideSearch();
    const [title, text, button] = WAITING[what];
    element("reconnect-title").textContent = title;
    element("reconnect-text").textContent = text;
    element("reconnect-abandon").textContent = button;
    this.reconnectPanel.classList.toggle("leaves", button !== "Cancel");
    this.show(this.reconnectPanel);
    window.setTimeout(() => {
      const showing = !this.reconnectPanel.classList.contains("hidden") && element("reconnect-title").textContent === title;
      if (!showing || this.saidWaiting === title) return; // once, however many tries it takes
      this.saidWaiting = title;
      this.callbacks.say(`${title}. ${text}`);
    }, 1_000);
  }

  hideWaiting() {
    this.saidWaiting = null;
    this.hide(this.reconnectPanel);
  }

  showNotice(notice: Notice) {
    this.notice = notice;
    this.hideWaiting();
    this.hideSearch();
    this.closePopovers();
    element("notice-title").textContent = notice.title;
    element("notice-text").textContent = notice.text;
    element("notice-main").textContent = notice.main.label;
    element("notice-other").textContent = notice.other?.label ?? "";
    element("notice-other").classList.toggle("hidden", !notice.other);
    element("notice-app").classList.toggle("hidden", !notice.offerApp);
    this.show(this.noticeLayer);
    element("notice-main").focus({ preventScroll: true });
  }

  hideNotice(id = this.notice?.id) {
    if (this.notice?.id !== id) return;
    this.notice = null;
    this.hide(this.noticeLayer);
  }

  updateLobby(model: GameModel, selfEmail: string) {
    // entering a lobby always hides the start screen — sessions driven via
    // the debug bridge never go through the start-button click handlers
    this.hide(this.startScreen);
    this.hideWaiting();
    this.currentRoomName = model.roomName;
    this.lobbyTitle.textContent = model.roomName ?? "";
    const kind = model.matchTarget === 2 ? "quick match" : "match";
    this.lobbySubtitle.textContent = model.isHost
      ? `You are hosting this table — ${kind} to ${model.matchTarget}`
      : `Waiting for the host to start — ${kind} to ${model.matchTarget}`;

    // Everyone sits where the deal will seat them, whoever is still to come.
    const host = model.members[model.members.length - 1];
    const seats = lobbySeats(model.members, selfEmail, model.lobbySeats);
    const full = model.members.length >= 4;
    const wasInList = this.botAsked || this.seatList.contains(document.activeElement);
    this.botAsked = false;
    this.seatList.innerHTML = "";
    let offered = false;
    for (const seat of seats) {
      const item = document.createElement("li");
      item.classList.add(`seat-view-${seat.view}`);
      const { member } = seat;
      if (member === null) {
        item.classList.add("empty-seat");
        if (model.isHost && (seat.seat !== undefined || seat.next)) {
          // each empty seat offers a bot for itself
          let button = this.addBotButton;
          if (offered) {
            button = document.createElement("button");
            button.type = "button";
            button.className = "add-bot-seat";
            button.addEventListener("click", () => this.seatBot(button));
          }
          offered = true;
          button.textContent = "Add a bot";
          button.setAttribute("aria-label", `Add a bot ${SEAT_PLACES[seat.view]}`);
          button.classList.remove("hidden");
          button.disabled = false;
          if (seat.seat === undefined) delete button.dataset.seat;
          else button.dataset.seat = String(seat.seat);
          item.append(button);
        } else {
          const ring = document.createElement("span");
          ring.className = "empty-ring";
          item.append(ring, "Empty");
        }
      } else {
        const profile = playerProfile(member, model.members);
        const away = model.lobbyAway?.includes(member) ?? false;
        item.classList.toggle("away-seat", away);
        const tags = [
          away ? "away" : null,
          member === host ? "host" : null,
          member === selfEmail ? "you" : seat.view === 2 ? "partner" : null,
        ].filter(Boolean);
        const identity = createPlayerIdentity(profile);
        // The list is redrawn on every change: only a new arrival sits down.
        if (!this.seatedMembers.has(member)) identity.classList.add("just-seated");
        const label = document.createElement("span");
        label.className = "seat-label";
        label.textContent = tags.join(" · ");
        item.append(identity, label);
        // host can remove anyone but themselves
        if (model.isHost && member !== selfEmail) {
          const kick = document.createElement("button");
          kick.type = "button";
          kick.className = "kick-button";
          kick.title = `Remove ${profile.displayName}`;
          kick.setAttribute("aria-label", kick.title);
          kick.textContent = "✕";
          kick.addEventListener("click", () => this.callbacks.onKick(member));
          item.append(kick);
        }
      }
      this.seatList.append(item);
    }

    this.seatedMembers = new Set(model.members);
    if (full || !model.isHost) {
      this.addBotButton.classList.add("hidden");
      this.addBotButton.disabled = true;
      this.lobbyControls.append(this.addBotButton);
    }
    this.startGameButton.classList.toggle("hidden", !model.isHost);
    this.startGameButton.disabled = !full;
    const missing = 4 - model.members.length;
    this.startGameButton.textContent = full ? "Start game" : `Waiting for ${missing} more`;
    const someoneAway = (model.lobbyAway?.length ?? 0) > 0;
    this.lobbyHint.textContent = model.isHost
      ? full
        ? someoneAway ? "The game can start once everyone is back." : "All seats taken. Ready when you are."
        : "Friends can join from their own browser, or tap the empty seat for a bot."
      : "";
    this.leaveTableButton.textContent = model.isHost ? "Close table" : "Leave table";

    this.show(this.lobbyPanel);
    // the button pressed went with the old list
    if (wasInList) {
      const next = this.seatList.querySelector<HTMLElement>("button:not(.kick-button):not(:disabled)");
      (next ?? (full && model.isHost ? this.startGameButton : this.lobbyTitle)).focus({ preventScroll: true });
    }
  }

  hideLobby() {
    this.hide(this.lobbyPanel);
    this.seatedMembers = new Set();
  }

  status(text: string, transient = false) {
    if (this.statusTimer !== null) {
      window.clearTimeout(this.statusTimer);
      this.statusTimer = null;
    }
    this.statusLine.textContent = text;
    this.startStatus.textContent = text === YOUR_TURN ? "" : text;
    this.statusLine.classList.toggle("visible", text.length > 0);
    this.statusLine.classList.toggle("your-turn", text === YOUR_TURN);
    if (transient && text.length > 0) {
      this.statusTimer = window.setTimeout(() => {
        this.statusLine.classList.remove("visible");
        this.startStatus.textContent = "";
      }, 2600);
    }
  }

  // One tap, one bot: the seat stops offering until the server answers.
  private seatBot(button: HTMLButtonElement) {
    this.botAsked = document.activeElement === button; // a button turned off loses the focus
    button.disabled = true;
    const seat = button.dataset.seat;
    this.callbacks.onAddBot(seat === undefined ? undefined : Number(seat));
  }

  yourTurn() {
    this.status(YOUR_TURN);
  }

  // Seconds left on our card, shown after "Your turn"; null takes it away.
  setTurnClock(seconds: number | null) {
    if (seconds === null) delete this.statusLine.dataset.clock;
    else this.statusLine.dataset.clock = String(seconds);
  }

  // Takes a message down if it's still the one showing, and leaves any other.
  clearStatus(...messages: readonly string[]) {
    if (messages.includes(this.statusLine.textContent ?? "")) this.status("");
  }

  // This sits over the table rather than in the busy HUD, so the player can
  // connect the winning card, seat, and point total in one glance.
  showTrickOutcome(taker: string, points: number, ours: boolean) {
    this.trickOutcome.textContent =
      points > 0 ? `${taker} the trick · +${points}` : `${taker} the trick`;
    this.trickOutcome.classList.toggle("ours", ours);
    this.trickOutcome.classList.add("visible");
  }

  hideTrickOutcome() {
    this.trickOutcome.classList.remove("visible", "ours");
  }

  // A call stays beside its player for the rest of the auction: a bid is a
  // seal, a pass is quiet text. Returns the new seal, for the effects to stamp.
  showBidEvent(playerIndex: PlayerIndex, bid: number | "pass"): HTMLElement | null {
    const action = document.getElementById(`seat-action-${playerIndex}`);
    if (!action) return null;
    document.querySelectorAll<HTMLElement>(".seat-action.raise").forEach((earlier) => {
      if (bid !== "pass") earlier.classList.add("superseded");
    });
    document.querySelectorAll(".seat-name-label.speaking").forEach((label) => {
      label.classList.remove("speaking");
    });
    action.classList.remove("pass", "raise", "superseded");
    action.classList.add("visible", bid === "pass" ? "pass" : "raise");
    const seat = action.closest(".seat-name-label");
    if (seat) {
      void (seat as HTMLElement).offsetWidth; // restart the avatar's reaction
      seat.classList.add("speaking");
    }
    let seal: HTMLElement | null = null;
    if (bid === "pass") {
      action.textContent = "Pass";
    } else {
      seal = document.createElement("span");
      seal.className = "seal";
      seal.textContent = String(bid);
      action.replaceChildren(seal);
    }
    if (playerIndex === 0) this.keepOffCards();
    return seal;
  }

  clearBidHistory() {
    document.querySelectorAll<HTMLElement>(".seat-action").forEach((action) => {
      action.classList.remove("visible", "raise", "pass", "superseded");
      action.replaceChildren();
      action.closest(".seat-name-label")?.classList.remove("speaking");
    });
  }

  // A table-wide punctuation mark for the deal and trump reveal. It never
  // accepts pointer input, so gameplay controls remain immediately usable.
  showTableMoment(
    symbol: string,
    title: string,
    detail: string,
    duration = 1_700,
    dismissible = false
  ) {
    if (this.tableMomentTimer !== null) window.clearTimeout(this.tableMomentTimer);
    this.tableMomentSymbol.textContent = symbol;
    this.tableMomentTitle.textContent = title;
    this.tableMomentDetail.textContent = detail;
    this.tableMomentHint.textContent = dismissible ? "tap anywhere to continue" : "";
    this.tableMoment.classList.toggle("trump", symbol !== "");
    this.tableMoment.classList.toggle("dismissible", dismissible);
    this.tableMoment.classList.remove("visible");
    void this.tableMoment.offsetWidth; // restart the entrance animation
    this.tableMoment.classList.add("visible");
    this.uiLayer.classList.add("table-announcing");
    this.tableMomentTimer = window.setTimeout(() => this.hideTableMoment(), duration);
  }

  showTrumpReveal(suit: Suit, revealer: string | null, duration: number) {
    const glyph = suitGlyph(suit);
    this.showTableMoment(glyph, trumpRevealCaption(revealer), `${glyph} is now live`, duration, true);
  }

  // The deal's note ("First four cards"), not a trump reveal.
  hideDealMoment() {
    if (this.tableMoment.classList.contains("visible") && !this.tableMoment.classList.contains("trump")) {
      this.hideTableMoment();
    }
  }

  hideTableMoment() {
    if (this.tableMomentTimer !== null) {
      window.clearTimeout(this.tableMomentTimer);
      this.tableMomentTimer = null;
    }
    this.tableMoment.classList.remove("visible", "dismissible");
    this.uiLayer.classList.remove("table-announcing");
  }

  setPacing(pacing: GamePacingProfile) {
    this.speedButton.textContent = pacing.reducedMotion
      ? "motion reduced"
      : `speed: ${pacing.speed}`;
    this.speedButton.disabled = pacing.reducedMotion;
    this.speedButton.title = pacing.reducedMotion
      ? "Reduced motion keeps every animation short"
      : "Change animation speed";
  }

  // The toggle shows the setting in force; a device that asks for reduced
  // motion can't be overruled from here, so the toggle says so and stays put.
  setMotion(reduced: boolean, forcedByDevice: boolean) {
    this.motionButton.textContent = `Reduce motion: ${reduced ? "on" : "off"}`;
    this.motionButton.setAttribute("aria-checked", String(reduced));
    this.motionButton.disabled = forcedByDevice;
    this.motionButton.title = forcedByDevice ? "Your device asks for reduced motion" : "";
  }

  // minBid is the lowest bid the server will accept; the opener must bid, so has no Pass. holder is whoever
  // has the bid to beat. The stakes shown are words only: the server keeps the score.
  showBidPanel(
    minBid: number,
    isOpening: boolean,
    holder: { name: string; partner: boolean } | null,
    match?: { us: number; them: number; target: number }
  ) {
    if (match) {
      const us = document.createElement("strong");
      us.className = "us";
      us.textContent = scoreText(match.us);
      const them = document.createElement("strong");
      them.className = "them";
      them.textContent = scoreText(match.them);
      const goal = document.createElement("span");
      const goalInfo = matchGoalNote(match.us, match.them, match.target);
      goal.className = goalInfo.urgent ? "goal match-point" : "goal";
      goal.textContent = goalInfo.text;
      this.bidMatch.replaceChildren("You ", us, " · Them ", them, " · ", goal);
      this.show(this.bidMatch);
    } else {
      this.hide(this.bidMatch);
    }
    const toBeat = minBid - 1;
    this.bidLabel.replaceChildren();
    if (isOpening) {
      this.bidLabel.textContent = "Opening bid";
    } else if (holder) {
      const who = document.createElement("strong");
      who.textContent = holder.name;
      this.bidLabel.append(who, ` holds ${toBeat}`);
      this.bidLabel.title = `${holder.name}${holder.partner ? ", your partner," : ""} holds ${toBeat}`;
    } else {
      this.bidLabel.textContent = `Beat ${toBeat}`;
    }
    // #bid-raise is the lowest bid that's allowed; any higher one is a chip beside it
    this.bidChips.querySelectorAll(".bid-extra").forEach((chip) => chip.remove());
    const dress = (chip: HTMLElement, value: number) => {
      chip.textContent = String(value);
      chip.dataset.bid = String(value);
      chip.setAttribute("aria-label", `Bid ${value}, ${stakesWords(value)}`);
      chip.style.setProperty("--heat", String(Math.max(0, value - 19) / (MAX_BID - 19)));
      chip.classList.toggle("safe", value < BOLD_BID);
      chip.classList.toggle("doubles", value === BOLD_BID && minBid < BOLD_BID);
    };
    dress(this.bidRaise, minBid);
    for (let value = minBid + 1; value <= MAX_BID; value++) {
      const chip = document.createElement("button");
      chip.type = "button";
      chip.className = "bid-chip bid-extra";
      dress(chip, value);
      this.bidChips.append(chip);
    }
    this.bidPass.classList.toggle("hidden", isOpening);
    this.bidAnswered = false;
    this.chooseBid(minBid);
    this.show(this.bidPanel);
    this.makeRoomForPrompt();
  }

  // `touched`: picked by a touch, which a second touch on the same bid confirms.
  private chooseBid(value: number, touched = false) {
    this.chosenBid = value;
    this.bidConfirmHint = touched;
    for (const chip of this.bidChips.querySelectorAll<HTMLElement>("[data-bid]")) {
      const chosen = Number(chip.dataset.bid) === value;
      chip.setAttribute("aria-pressed", String(chosen));
      chip.tabIndex = chosen ? 0 : -1; // the arrow keys go to the others
    }
    this.showChosenBid(value);
  }

  // The stakes show the bid picked, or the one under the mouse.
  private showChosenBid(value: number) {
    this.bidPanel.classList.toggle("bold", value >= BOLD_BID);
    const stakes = document.createElement("span");
    stakes.className = "bid-stakes-pill";
    stakes.textContent = value >= BOLD_BID ? "±2 pts" : "±1 pt";
    this.bidStakes.replaceChildren(stakes);
    if (this.bidConfirmHint && value === this.chosenBid) {
      const hint = document.createElement("span");
      hint.className = "bid-confirm-hint";
      hint.textContent = `Tap ${value} again`;
      this.bidStakes.append(hint);
    }
  }

  private answerBid(bid: number | "pass") {
    if (this.bidAnswered) return;
    this.bidAnswered = true;
    if (bid === "pass") this.callbacks.onPass();
    else this.callbacks.onBid(bid);
  }

  hideBidPanel() {
    this.hide(this.bidPanel);
    this.makeRoomForPrompt();
  }

  showTrumpPanel() {
    this.show(this.trumpPanel);
    this.makeRoomForPrompt();
  }

  hideTrumpPanel() {
    this.hide(this.trumpPanel);
    this.makeRoomForPrompt();
  }

  // The fan's size on screen follows the camera and the camera follows the window's shape, which the
  // rules that place a prompt can't see. So a prompt moves as little as it can from where they put it, to
  // sit between the partner and the cards. Where it can't clear both the cards win, because they're what
  // the player is deciding on, and the partner rises out of its way as far as the score lets it.
  //
  // On a short phone a prompt takes the whole gap over the hand, the side seats
  // with it. They rise until the prompt closes, and the partner rises too if
  // their calls would land on its name. Offsets ignore the lift already applied.
  private makeRoomForPrompt() {
    const prompt = [this.bidPanel, this.trumpPanel].find((panel) => !panel.classList.contains("hidden"));
    let promptRise = 0;
    let sideLift = 0;
    let partnerLift = 0;
    if (prompt) {
      const fanTop = this.callbacks.fanTop();
      const scoreBottom = this.scoreDisplay.getBoundingClientRect().bottom;
      const partner = document.getElementById("seat-label-2");
      const tag = partner?.querySelector<HTMLElement>(".partner-tag");
      const marker = partner?.querySelector<HTMLElement>(".seat-marker");
      // The partner's name and tag sit beside the ring, so whichever reaches lower is their bottom.
      const partnerTop = partner ? partner.offsetTop - partner.offsetHeight / 2 : 0;
      const partnerBottom =
        partner && tag && marker
          ? partnerTop + Math.max(tag.offsetTop + tag.offsetHeight, marker.offsetTop + marker.offsetHeight)
          : scoreBottom;
      if (fanTop !== null) {
        const onCards = prompt.offsetTop + prompt.offsetHeight + FAN_CLEARANCE - fanTop;
        const underPartner = prompt.offsetTop - partnerBottom - PROMPT_CLEARANCE;
        const underScore = prompt.offsetTop - scoreBottom - PROMPT_CLEARANCE;
        const wanted = onCards > underPartner ? onCards : Math.max(onCards, Math.min(0, underPartner));
        promptRise = Math.ceil(Math.min(wanted, underScore));
      }
      const promptTop = prompt.offsetTop - promptRise;
      const span = prompt.getBoundingClientRect();
      const sides = [1, 3].flatMap((seat) => {
        const label = document.getElementById(`seat-label-${seat}`);
        const name = label?.querySelector<HTMLElement>(".player-copy");
        const ring = label?.querySelector<HTMLElement>(".seat-marker");
        return label && name ? [{ label, name, ring }] : [];
      });
      for (const { label, name, ring } of sides) {
        // The ring reaches further in than the name on some tables, so whichever does counts.
        const across = [name, ring].flatMap((el) => (el ? [el.getBoundingClientRect()] : []));
        const left = Math.min(...across.map((box) => box.left)) - PROMPT_CLEARANCE;
        const right = Math.max(...across.map((box) => box.right)) + PROMPT_CLEARANCE;
        if (right <= span.left || left >= span.right) continue;
        const nameBottom = label.offsetTop - label.offsetHeight / 2 + name.offsetTop + name.offsetHeight;
        sideLift = Math.max(sideLift, Math.ceil(nameBottom + PROMPT_CLEARANCE - promptTop));
      }
      if (partner && marker) {
        const markerTop = partner.offsetTop - marker.offsetHeight / 2;
        const callTop = sideLift > 0 && sides[0] ? sides[0].label.offsetTop - sideLift - SEAT_CALL_RISE : Infinity;
        const highest = Math.min(promptTop - PROMPT_CLEARANCE, callTop);
        partnerLift = Math.ceil(Math.max(0, Math.min(partnerBottom - highest, markerTop - scoreBottom - 4)));
      }
    }
    this.uiLayer.style.setProperty("--prompt-rise", `${promptRise}px`);
    // the opening-hand cue goes above the prompt, however many rows its bids take
    if (prompt) this.uiLayer.style.setProperty("--prompt-height", `${prompt.offsetHeight}px`);
    // Where the seats have to move out of the way, the prompt waits for them before it comes in,
    // rather than landing on their names while they slide.
    const lifting =
      prompt !== undefined &&
      (`${Math.max(0, sideLift)}px` !== this.uiLayer.style.getPropertyValue("--seat-lift") ||
        `${partnerLift}px` !== this.uiLayer.style.getPropertyValue("--partner-lift")) &&
      (sideLift > 0 || partnerLift > 0);
    this.uiLayer.classList.toggle("seats-making-room", lifting);
    this.uiLayer.style.setProperty("--seat-lift", `${Math.max(0, sideLift)}px`);
    this.uiLayer.style.setProperty("--partner-lift", `${partnerLift}px`);
  }

  setExposeVisible(visible: boolean) {
    this.exposeButton.classList.toggle("hidden", !visible);
    this.keepOffCards();
  }

  // The rules that place the reveal button and our own call can't see how far the fan reaches either,
  // so they rise off the cards the way a prompt does.
  public keepOffCards() {
    const fanTop = this.callbacks.fanTop();
    const rise = (el: HTMLElement) =>
      fanTop === null ? 0 : Math.ceil(Math.max(0, el.offsetTop + el.offsetHeight + FAN_CLEARANCE - fanTop));
    this.uiLayer.style.setProperty("--expose-rise", `${rise(this.exposeButton)}px`);
    const ownCall = document.getElementById("seat-action-0");
    if (ownCall) this.uiLayer.style.setProperty("--own-call-rise", `${rise(ownCall)}px`);
  }

  showPlayHint(message: string, durationMs = 1600) {
    if (this.playHintTimer !== null) {
      window.clearTimeout(this.playHintTimer);
      this.playHintTimer = null;
    }
    this.playHintEl.textContent = message;
    this.callbacks.say(message);
    this.show(this.playHintEl);
    this.playHintTimer = window.setTimeout(() => this.hidePlayHint(), durationMs);
  }

  hidePlayHint() {
    if (this.playHintTimer !== null) {
      window.clearTimeout(this.playHintTimer);
      this.playHintTimer = null;
    }
    this.hide(this.playHintEl);
  }

  setLeaveArmPrompt(prompt: string) {
    this.leaveArmPrompt = prompt;
  }

  private triggerNextHand() {
    if (this.nextHandButton.classList.contains("hidden")) return;
    this.cancelAutoDeal();
    this.hide(this.nextHandButton);
    this.resultWait.textContent = "dealing…";
    this.show(this.resultWait);
    this.callbacks.onNextHand();
  }

  // Counts down to the next deal. autoSeconds: as the host we deal by ourselves then, or just before the server
  // would. The server's own deadline shows in its last seconds, to everyone.
  private startDealClock(autoSeconds: number | null) {
    this.cancelAutoDeal();
    this.autoDealAt = autoSeconds === null ? null : Date.now() + autoSeconds * 1000;
    this.autoDealTimer = window.setInterval(() => this.tickDeal(), 250);
    this.tickDeal();
  }

  private tickDeal() {
    const secondsTo = (at: number | null) => (at === null ? null : Math.max(0, Math.ceil((at - Date.now()) / 1000)));
    const server = secondsTo(this.dealDeadline);
    const own = secondsTo(this.autoDealAt);
    if (!this.nextHandButton.classList.contains("hidden")) {
      if (own !== null && Math.min(own, server === null ? own : server - 1) <= 0) return this.triggerNextHand();
      const left = own ?? (server !== null && server <= DEAL_CLOCK_SECONDS ? server : null);
      this.nextHandButton.textContent = left === null ? "Next hand" : `Next hand (${left})`;
      this.nextHandButton.setAttribute("aria-label", "Next hand"); // not read again every second
    } else if (this.resultWait.textContent?.startsWith(HOST_DEALS)) {
      this.resultWait.textContent =
        server !== null && server <= DEAL_CLOCK_SECONDS ? `${HOST_DEALS} ${server}` : HOST_DEALS;
    }
  }

  // The server's own deadline for the next deal (Date.now() milliseconds). It can come before the result shows.
  setDealDeadline(deadline: number | null) {
    this.dealDeadline = deadline;
    if (this.autoDealTimer !== null) this.tickDeal();
  }

  private cancelAutoDeal() {
    if (this.autoDealTimer !== null) {
      window.clearInterval(this.autoDealTimer);
      this.autoDealTimer = null;
    }
    this.autoDealAt = null;
  }

  // Between hands: the verdict, the wording of its points, and either the
  // host's deal button or a waiting note for everyone else. Returns the parts
  // the effects animate. Everything is in place straight away.
  showHandResult(copy: HandResultCopy, note: string, isHost: boolean, autoDealSeconds = 5) {
    this.cancelAutoDeal();
    this.stopKintsugiAnim();
    this.resultPanel.classList.remove("match");
    this.uiLayer.classList.remove("match-over-up");
    this.hide(this.kintsugiHero);
    this.hide(this.kintsugiFx);
    this.hide(this.resultTeam);
    this.hide(this.resultTitle);
    this.show(this.resultSeal);
    this.show(this.resultDetail);
    this.show(this.resultNote);
    this.resultSeal.textContent = copy.seal;
    this.resultDetail.textContent = copy.detail;
    this.resultDelta.textContent = copy.points ?? "";
    this.resultDelta.classList.toggle("hidden", copy.points === null);
    this.resultNote.textContent = note;
    this.resultPts.textContent = "";
    this.hide(this.resultPts);
    this.hide(this.resultStandings);
    this.hide(this.resultHands);
    this.hide(this.resultClaim);
    this.hide(this.resultClaimSaved);
    this.hide(this.matchActions);
    this.hide(this.goHomeButton);
    if (isHost) {
      this.show(this.nextHandButton);
      this.hide(this.resultWait);
    } else {
      this.hide(this.nextHandButton);
      this.resultWait.textContent = HOST_DEALS;
      this.show(this.resultWait);
    }
    this.startDealClock(isHost ? autoDealSeconds : null);
    this.showResultPanel();
    return {
      seal: this.resultSeal,
      detail: this.resultDetail,
      delta: copy.points === null ? null : this.resultDelta,
    };
  }

  showMatchOver(
    ourGamePoints: number,
    theirGamePoints: number,
    weWon: boolean,
    _hands: number,
    target: number,
    _handResults: readonly number[],
    _team: readonly PlayerProfile[],
    _finalHand = "",
    unnamed = false,
    pointsLine = ""
  ) {
    this.cancelAutoDeal();
    this.stopKintsugiAnim();
    this.resultPanel.classList.add("match");
    this.uiLayer.classList.add("match-over-up");

    // Hide between-hand elements; keep DOM nodes intact for layout tests
    this.hide(this.resultTeam);
    this.hide(this.resultSeal);
    this.resultDetail.textContent = "";
    this.hide(this.resultDetail);
    this.resultNote.textContent = "";
    this.hide(this.resultNote);
    this.resultHands.innerHTML = "";
    this.hide(this.resultHands);

    // Build Sumi-e Kintsugi Hero (3D flipping cards + lacquer disc + live-swept black Enso marker)
    const bustLabel =
      target > 0 && theirGamePoints <= -target
        ? "THEY BUSTED"
        : target > 0 && ourGamePoints <= -target
          ? "BUSTED"
          : "";
    const scoreStr = `${scoreText(ourGamePoints)} – ${scoreText(theirGamePoints)}`;

    const rays = document.createElement("div");
    rays.className = weWon ? "ks-rays" : "ks-rays hidden";

    const fan = document.createElement("div");
    fan.className = "ks-fan-cards";
    for (const side of ["left", "right"] as const) {
      const slot = document.createElement("div");
      slot.className = `ks-card-slot ${side}`;
      const card3d = document.createElement("div");
      card3d.className = weWon
        ? `ks-card-3d flip-win-${side}`
        : "ks-card-3d stay-facedown";
      const face = document.createElement("div");
      face.className = `ks-card-face ${side === "left" ? "jh" : "s9"}`;
      const back = document.createElement("div");
      back.className = "ks-card-back";
      card3d.append(face, back);
      slot.append(card3d);
      fan.append(slot);
    }

    const medallion = document.createElement("div");
    medallion.className = "ks-medallion-wrap";
    const disc = document.createElement("img");
    disc.className = "ks-disc-layer";
    disc.src = weWon ? "/textures/kintsugi-disc-win.webp" : "/textures/kintsugi-disc-loss.webp";
    disc.alt = "";
    const enso = document.createElement("img");
    enso.className = "ks-enso-layer";
    enso.src = weWon ? "/textures/kintsugi-enso-win.webp" : "/textures/kintsugi-enso-loss.webp";
    enso.alt = "";
    const sheen = document.createElement("div");
    sheen.className = weWon ? "ks-medallion-sheen" : "ks-medallion-sheen hidden";

    const overlay = document.createElement("div");
    overlay.className = "ks-score-overlay";
    const scoreEl = document.createElement("div");
    scoreEl.className = weWon ? "ks-score-text" : "ks-score-text loss";
    scoreEl.textContent = scoreStr;
    overlay.append(scoreEl);
    if (bustLabel) {
      const bustEl = document.createElement("div");
      bustEl.className = "ks-bust-stamp";
      bustEl.textContent = bustLabel;
      overlay.append(bustEl);
    }
    medallion.append(disc, enso, sheen, overlay);

    this.kintsugiHero.replaceChildren(rays, fan, medallion);
    rays.setAttribute("aria-hidden", "true");
    fan.setAttribute("aria-hidden", "true");
    this.kintsugiHero.onclick = () => {
      this.kintsugiHero.classList.add("flick");
      window.setTimeout(() => this.kintsugiHero.classList.remove("flick"), 360);
    };
    this.show(this.kintsugiHero);

    this.resultTitle.textContent = weWon ? "You Win" : "Match Lost";
    this.show(this.resultTitle);

    this.resultPts.textContent = "";
    this.hide(this.resultPts);

    this.hide(this.resultClaimSaved);
    if (unnamed) {
      this.resultClaimInput.value = "";
      this.show(this.resultClaim);
    } else {
      this.hide(this.resultClaim);
    }
    // Keep a fixed-height reserved slot from Frame 0 so arriving Standings never shifts the medallion.
    this.resultStandings.innerHTML = pointsLine
      ? `<div class="ks-rank-placeholder">${pointsLine}</div>`
      : "";
    this.show(this.resultStandings);
    this.hide(this.nextHandButton);
    this.hide(this.resultWait);
    this.hide(this.resultDelta);
    this.show(this.matchActions);
    this.show(this.goHomeButton);
    this.showResultPanel();
    this.startKintsugiAnim(weWon, enso, medallion);
    return { team: this.resultTeam, title: this.resultTitle, seal: this.resultSeal };
  }

  // The player's choice or the device's: GameState puts the class on for either.
  private isReducedMotion(): boolean {
    return document.documentElement.classList.contains("reduce-motion");
  }

  private stopKintsugiAnim() {
    if (this.kintsugiEnsoRaf !== null) {
      window.cancelAnimationFrame(this.kintsugiEnsoRaf);
      this.kintsugiEnsoRaf = null;
    }
    if (this.kintsugiFxRaf !== null) {
      window.cancelAnimationFrame(this.kintsugiFxRaf);
      this.kintsugiFxRaf = null;
    }
  }

  private startKintsugiAnim(won: boolean, ensoEl: HTMLElement, medallionEl: HTMLElement) {
    this.stopKintsugiAnim();
    if (this.isReducedMotion()) {
      ensoEl.style.webkitMaskImage = "none";
      ensoEl.style.maskImage = "none";
      this.hide(this.kintsugiFx);
      return;
    }

    this.show(this.kintsugiFx);
    const canvas = this.kintsugiFx;
    const panelRect = this.resultPanel.getBoundingClientRect();
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    const cw = Math.max(320, Math.round(panelRect.width));
    const ch = Math.max(420, Math.round(panelRect.height));
    canvas.width = cw * dpr;
    canvas.height = ch * dpr;
    const ctx = canvas.getContext("2d");
    if (ctx) ctx.scale(dpr, dpr);

    interface KsParticle {
      x: number;
      y: number;
      vx: number;
      vy: number;
      r: number;
      rot: number;
      vrot: number;
      flake: boolean;
      color: string;
      life: number;
      decay: number;
    }
    interface KsMote {
      x: number;
      y: number;
      vx: number;
      vy: number;
      r: number;
      phase: number;
    }
    const particles: KsParticle[] = [];
    const motes: KsMote[] = [];
    if (won) {
      for (let i = 0; i < 16; i++) {
        motes.push({
          x: Math.random() * cw,
          y: Math.random() * ch,
          vy: -(0.16 + Math.random() * 0.24),
          vx: (Math.random() - 0.5) * 0.15,
          r: 1.1 + Math.random() * 1.8,
          phase: Math.random() * Math.PI * 2,
        });
      }
    }

    const setEnsoMask = (deg: number) => {
      if (deg <= 0) {
        const mask = "conic-gradient(from 188deg at 50.6% 48.2%, transparent 0deg, transparent 360deg)";
        ensoEl.style.webkitMaskImage = mask;
        ensoEl.style.maskImage = mask;
      } else if (deg >= 360) {
        ensoEl.style.webkitMaskImage = "none";
        ensoEl.style.maskImage = "none";
        ensoEl.classList.add("alive");
      } else {
        const soft = Math.min(360, deg + 18);
        const mask = `conic-gradient(from 188deg at 50.6% 48.2%, #000 0deg, #000 ${deg.toFixed(1)}deg, transparent ${soft.toFixed(1)}deg, transparent 360deg)`;
        ensoEl.style.webkitMaskImage = mask;
        ensoEl.style.maskImage = mask;
      }
    };
    setEnsoMask(0);

    const tStart = performance.now() + 230;
    const sweepDur = 560;
    let lastSprayDeg = 0;

    const animateEnso = (now: number) => {
      if (now < tStart) {
        this.kintsugiEnsoRaf = window.requestAnimationFrame(animateEnso);
        return;
      }
      const t = Math.min(1, (now - tStart) / sweepDur);
      const eased = 1 - Math.pow(1 - t, 2.35);
      const deg = eased * 360;
      setEnsoMask(deg);
      ensoEl.style.transform = t < 1 ? `rotate(${(-7 * (1 - eased)).toFixed(2)}deg)` : "";

      if (ctx && deg > 10 && deg < 342 && deg - lastSprayDeg >= (won ? 6 : 16)) {
        lastSprayDeg = deg;
        const pRect = this.resultPanel.getBoundingClientRect();
        const mRect = medallionEl.getBoundingClientRect();
        const cx = mRect.left - pRect.left + mRect.width * 0.506;
        const cy = mRect.top - pRect.top + mRect.height * 0.482;
        const brushRadius = mRect.width * 0.345;
        const rad = (188 + deg - 90) * (Math.PI / 180);
        const tx = cx + Math.cos(rad) * brushRadius;
        const ty = cy + Math.sin(rad) * brushRadius;
        const tanX = -Math.sin(rad);
        const tanY = Math.cos(rad);
        const outX = Math.cos(rad);
        const outY = Math.sin(rad);
        const count = won ? 2 : 1;
        for (let k = 0; k < count; k++) {
          const spd = won ? 1.5 + Math.random() * 3.2 : 0.8 + Math.random() * 1.3;
          const spread = (Math.random() - 0.35) * 1.35;
          const isGold = won && Math.random() < 0.48;
          const isRed = won && !isGold && Math.random() < 0.18;
          particles.push({
            x: tx + (Math.random() - 0.5) * 8,
            y: ty + (Math.random() - 0.5) * 8,
            vx: (tanX * 0.72 + outX * (0.55 + spread)) * spd,
            vy: (tanY * 0.72 + outY * (0.55 + spread)) * spd,
            r: isGold ? 1.7 + Math.random() * 2.9 : 1.2 + Math.random() * 2.8,
            rot: Math.random() * Math.PI,
            vrot: (Math.random() - 0.5) * 0.18,
            flake: isGold,
            color: isGold ? "#d9ac52" : isRed ? "#a33c2e" : "#1c1714",
            life: 1,
            decay: 0.014 + Math.random() * 0.014,
          });
        }
      }
      if (t < 1) {
        this.kintsugiEnsoRaf = window.requestAnimationFrame(animateEnso);
      } else {
        this.kintsugiEnsoRaf = null;
      }
    };
    this.kintsugiEnsoRaf = window.requestAnimationFrame(animateEnso);

    if (ctx) {
      const renderFx = () => {
        ctx.clearRect(0, 0, cw, ch);
        for (const m of motes) {
          m.x += m.vx;
          m.y += m.vy;
          m.phase += 0.025;
          if (m.y < -10) {
            m.y = ch + 10;
            m.x = Math.random() * cw;
          }
          ctx.globalAlpha = 0.13 + Math.sin(m.phase) * 0.1;
          ctx.fillStyle = "#cfa049";
          ctx.beginPath();
          ctx.arc(m.x, m.y, m.r, 0, Math.PI * 2);
          ctx.fill();
        }
        let aliveParticles = 0;
        for (const p of particles) {
          if (p.life <= 0) continue;
          aliveParticles++;
          p.x += p.vx;
          p.y += p.vy;
          p.vx *= 0.95;
          p.vy = p.vy * 0.95 + 0.04;
          p.rot += p.vrot;
          p.life -= p.decay;
          ctx.save();
          ctx.globalAlpha = Math.max(0, p.life * 0.88);
          ctx.translate(p.x, p.y);
          ctx.rotate(p.rot);
          ctx.fillStyle = p.color;
          if (p.flake) {
            ctx.fillRect(-p.r, -p.r * 0.55, p.r * 2, p.r * 1.1);
          } else {
            ctx.beginPath();
            ctx.arc(0, 0, p.r, 0, Math.PI * 2);
            ctx.fill();
          }
          ctx.restore();
        }
        ctx.globalAlpha = 1;
        if (won || aliveParticles > 0 || this.kintsugiEnsoRaf !== null) {
          this.kintsugiFxRaf = window.requestAnimationFrame(renderFx);
        } else {
          this.kintsugiFxRaf = null;
        }
      };
      this.kintsugiFxRaf = window.requestAnimationFrame(renderFx);
    }
  }

  updateMatchOverStandings(data: StandingsData, earnedPts: number) {
    if (!this.resultPanel.classList.contains("match")) return;
    const card = matchStandingsCard(data, earnedPts);
    this.hide(this.resultPts);
    if (card.named) {
      this.hide(this.resultClaim);
      this.hide(this.resultClaimSaved);
    }

    const isLeader = card.named && card.rank === 1;
    const row = document.createElement("div");
    row.className = "ks-rank-row";

    const coin = document.createElement("div");
    coin.className = isLeader
      ? "ks-rank-coin leader"
      : card.named && card.rank > 0
        ? "ks-rank-coin"
        : "ks-rank-coin unranked";
    const coinNum = document.createElement("span");
    coinNum.className = "ks-rank-coin-num";
    coinNum.textContent = card.named && card.rank > 0 ? `#${card.rank}` : "—";
    coin.append(coinNum);

    const copy = document.createElement("div");
    copy.className = "ks-rank-copy";

    const nums = document.createElement("div");
    nums.className = "ks-rank-nums";
    const total = document.createElement("span");
    total.className = "ks-pts-total";
    const startPts = Math.max(0, card.weeklyPoints - card.earnedPts);
    const reduced = this.isReducedMotion();
    total.textContent = `${reduced || card.earnedPts <= 0 ? card.weeklyPoints : startPts} pts`;
    nums.append(total);

    if (card.earnedPts > 0) {
      const gain = document.createElement("span");
      gain.className = "ks-pts-gain";
      gain.textContent = `+${card.earnedPts}`;
      nums.append(gain);
    }

    const svgNS = "http://www.w3.org/2000/svg";
    const svg = document.createElementNS(svgNS, "svg");
    svg.setAttribute("class", "ks-brush-line");
    svg.setAttribute("viewBox", "0 0 156 10");
    svg.setAttribute("aria-hidden", "true");
    const path = document.createElementNS(svgNS, "path");
    path.setAttribute("class", "ks-brush-path");
    path.setAttribute("d", "M2 6 C 46 3.5, 108 4.2, 154 5.5");
    path.setAttribute("fill", "none");
    path.setAttribute("stroke", "#221c19");
    path.setAttribute("stroke-width", "2.6");
    path.setAttribute("stroke-linecap", "round");
    path.setAttribute("opacity", "0.82");
    svg.append(path);

    const sub = document.createElement("div");
    sub.className = isLeader ? "ks-rank-sub leader" : "ks-rank-sub";
    sub.textContent = card.goalLabel;

    copy.append(nums, svg, sub);
    row.append(coin, copy);
    this.resultStandings.replaceChildren(row);
    this.show(this.resultStandings);

    if (!reduced && card.earnedPts > 0) {
      window.setTimeout(() => {
        const t0 = performance.now();
        const dur = 560;
        const tick = (now: number) => {
          const p = Math.min(1, (now - t0) / dur);
          const eased = 1 - Math.pow(1 - p, 3);
          total.textContent = `${Math.round(startPts + (card.weeklyPoints - startPts) * eased)} pts`;
          if (p < 1) window.requestAnimationFrame(tick);
        };
        window.requestAnimationFrame(tick);
      }, 420);
    }
  }

  private showResultPanel() {
    this.hideTableMoment();
    this.hidePlayHint();
    this.show(this.resultPanel);
    this.uiLayer.classList.add("result-up");
  }

  hideResult() {
    this.cancelAutoDeal();
    this.dealDeadline = null;
    this.stopKintsugiAnim();
    this.hideTableMoment();
    this.hide(this.resultPanel);
    this.uiLayer.classList.remove("result-up", "match-over-up");
  }

  // Someone walked out (or timed out of their reconnect grace): the
  // survivors choose between a bot replacement and ending the match.
  showAbandonPanel(name: string) {
    // nothing is dealt during the vote; after it the server says how long is left
    this.dealDeadline = null;
    if (!this.resultPanel.classList.contains("hidden")) this.startDealClock(null);
    this.abandonText.textContent = `${name} abandoned the match.`;
    this.show(this.abandonPanel);
  }

  hideAbandonPanel() {
    this.hide(this.abandonPanel);
  }

  // Between hands, the deal duty can move when a seat is replaced: flip
  // the open result panel between the deal button and the waiting note.
  setNextHandRole(isActingHost: boolean) {
    if (this.resultPanel.classList.contains("hidden")) return;
    if (this.goHomeButton.classList.contains("hidden") === false) return; // match-over panel
    if (isActingHost) {
      this.show(this.nextHandButton);
      this.hide(this.resultWait);
    } else {
      this.hide(this.nextHandButton);
      this.resultWait.textContent = HOST_DEALS;
      this.show(this.resultWait);
    }
    this.startDealClock(null);
  }

  private setStandingsTab(window: StandingsWindow) {
    this.standingsWindow = window;
    for (const button of this.standingsTabs.querySelectorAll<HTMLButtonElement>(".standings-tab")) {
      const active = button.dataset.window === window;
      button.classList.toggle("active", active);
      button.setAttribute("aria-selected", active ? "true" : "false");
    }
  }

  private standingsAccent(name: string): string {
    let hash = 0;
    for (const ch of name.toLowerCase()) hash = (hash * 31 + ch.charCodeAt(0)) >>> 0;
    return `hsl(${hash % 360} 28% 40%)`;
  }

  private formatStandingsMeta(played: number, won: number, handsWon: number): string {
    const handsLabel = handsWon === 1 ? "1 hand" : `${handsWon} hands`;
    if (played <= 0) {
      return handsWon > 0 ? `${handsLabel} won` : "No matches yet";
    }
    const lost = Math.max(0, played - won);
    const pct = Math.round((won / played) * 100);
    return handsWon > 0
      ? `${won}W – ${lost}L · ${pct}% · ${handsLabel}`
      : `${won}W – ${lost}L · ${pct}%`;
  }

  private buildStandingsRow(row: StandingsRow): HTMLLIElement {
    const item = document.createElement("li");
    item.className = "standings-row";
    if (row.rank <= 3) item.classList.add("top-three");
    if (row.isYou) item.classList.add("is-you");

    const rank = document.createElement("span");
    rank.className = "standings-rank";
    if (row.rank >= 1 && row.rank <= 3) rank.classList.add(`rank-${row.rank}`);
    rank.textContent = `${row.rank}`;

    const avatar = document.createElement("span");
    avatar.className = row.isYou ? "standings-avatar is-you" : "standings-avatar";
    if (!row.isYou) avatar.style.setProperty("--avatar-accent", this.standingsAccent(row.name));
    avatar.textContent = monogram(row.name) || "•";

    const main = document.createElement("div");
    main.className = "standings-row-main";

    const nameLine = document.createElement("div");
    nameLine.className = "standings-row-name-line";
    const name = document.createElement("span");
    name.className = "leaderboard-name";
    name.textContent = row.name;
    nameLine.append(name);
    if (row.isYou) {
      const chip = document.createElement("span");
      chip.className = "standings-you-chip";
      chip.textContent = "you";
      nameLine.append(chip);
    }

    const meta = document.createElement("div");
    meta.className = "standings-row-meta";
    meta.textContent = this.formatStandingsMeta(row.played, row.won, row.handsWon);
    main.append(nameLine, meta);

    const score = document.createElement("span");
    score.className = "standings-points";
    const num = document.createElement("span");
    num.className = "standings-points-num";
    num.textContent = `${row.points}`;
    const unit = document.createElement("span");
    unit.className = "standings-points-unit";
    unit.textContent = "pts";
    score.append(num, unit);

    item.append(rank, avatar, main, score);
    return item;
  }

  // Rich Table Points standings with personal summary and This Week / All Time window.
  showStandings(data: StandingsData) {
    this.setStandingsTab(data.window);
    this.leaderboardList.classList.remove("loading");

    // Personal standing card
    const { you } = data;
    this.standingsYou.innerHTML = "";
    this.standingsYou.classList.toggle("unranked", you.rank === 0);

    const avatar = document.createElement("span");
    avatar.className = you.named ? "standings-avatar is-you" : "standings-avatar";
    avatar.textContent = monogram(you.name) || "•";

    const copy = document.createElement("div");
    copy.className = "standings-you-copy";
    const top = document.createElement("div");
    top.className = "standings-you-top";
    const nameEl = document.createElement("span");
    nameEl.className = "standings-you-name";
    nameEl.textContent = you.name;
    const rankEl = document.createElement("span");
    rankEl.className = "standings-you-rank";
    rankEl.textContent = you.rank > 0 ? `#${you.rank}` : "Unranked";
    top.append(nameEl, rankEl);

    const sub = document.createElement("div");
    sub.className = "standings-you-sub";
    if (!you.named) {
      sub.classList.add("nudge");
      sub.textContent = "Set a name below to appear on the board";
    } else if (you.points === 0 && you.played === 0 && you.handsPlayed === 0) {
      sub.textContent = "Finish a hand or match to earn your first points";
    } else {
      sub.textContent = this.formatStandingsMeta(you.played, you.won, you.handsWon);
    }
    copy.append(top, sub);

    const score = document.createElement("span");
    score.className = "standings-you-score";
    const num = document.createElement("span");
    num.className = "standings-points-num";
    num.textContent = `${you.points}`;
    const unit = document.createElement("span");
    unit.className = "standings-points-unit";
    unit.textContent = "pts";
    score.append(num, unit);

    const row = document.createElement("div");
    row.className = "standings-you-row";
    row.append(avatar, copy, score);
    this.standingsYou.append(row);

    if (!you.named) {
      const form = document.createElement("form");
      form.className = "name-claim";
      const input = document.createElement("input");
      input.type = "text";
      limitName(input);
      input.placeholder = this.nameRefused ? NAME_REFUSED : "Pick a name for the board";
      input.setAttribute("aria-label", "Pick a name for the board");
      input.autocomplete = "off";
      const submit = document.createElement("button");
      submit.type = "submit";
      submit.textContent = "Save";
      form.append(input, submit);
      form.addEventListener("submit", (event) => {
        event.preventDefault();
        const claimed = input.value.trim();
        const low = claimed.toLowerCase();
        if (!claimed || low === "player" || low === "guest") return;
        this.playerNameInput.value = claimed;
        this.refreshHomeAvatar();
        this.leaderboardList.classList.add("loading");
        this.callbacks.onClaimName(claimed, true);
      });
      this.standingsYou.append(form);
    }
    this.show(this.standingsYou);

    // Public leaderboard list
    this.leaderboardList.innerHTML = "";
    if (data.rows.length === 0) {
      const empty = document.createElement("li");
      empty.className = "leaderboard-empty";
      empty.textContent =
        data.window === "week"
          ? "No ranked games yet this week — finish a match to claim #1."
          : "No ranked games yet — finish a match to claim #1.";
      this.leaderboardList.append(empty);
    } else {
      for (const row of data.rows) {
        this.leaderboardList.append(this.buildStandingsRow(row));
      }
      if (you.rank > 0 && !data.rows.some((row) => row.isYou)) {
        const divider = document.createElement("li");
        divider.className = "standings-divider";
        divider.setAttribute("aria-hidden", "true");
        divider.textContent = "···";
        this.leaderboardList.append(
          divider,
          this.buildStandingsRow({
            rank: you.rank,
            name: you.name,
            points: you.points,
            played: you.played,
            won: you.won,
            handsWon: you.handsWon,
            isYou: true,
          })
        );
      }
    }
    this.show(this.leaderboardPanel);
  }

  // Legacy completed-match standings fallback.
  showLeaderboard(rows: ReadonlyArray<{ name: string; played: number; won: number }>) {
    this.hide(this.standingsYou);
    this.leaderboardList.classList.remove("loading");
    this.leaderboardList.innerHTML = "";
    if (rows.length === 0) {
      this.leaderboardList.innerHTML =
        `<li class="leaderboard-empty">No ranked games yet — finish a match to claim #1.</li>`;
    }
    rows.forEach((row, index) => {
      this.leaderboardList.append(
        this.buildStandingsRow({
          rank: index + 1,
          name: row.name,
          points: row.won,
          played: row.played,
          won: row.won,
          handsWon: 0,
          isYou: false,
        })
      );
    });
    this.show(this.leaderboardPanel);
  }

  // The in-game escape hatches (leave + emotes): visible only while a
  // match is in progress.
  setLeaveMatchVisible(visible: boolean) {
    this.disarmLeaveMatch();
    this.leaveMatchButton.classList.toggle("hidden", !visible);
    this.emoteButton.classList.toggle("hidden", !visible);
    if (!visible) this.hide(this.emoteStrip);
  }

  // The match HUD shows from the first deal until we're back at the home page.
  setInMatch(inMatch: boolean) {
    this.uiLayer.classList.toggle("in-match", inMatch);
    this.closePopovers();
  }

  setArrangeAvailable(available: boolean, trumpKnown: boolean) {
    this.arrangeButton.classList.toggle("hidden", !available);
    this.arrangeTrumpButton.disabled = !trumpKnown;
    this.arrangeTrumpButton.title = trumpKnown
      ? "Put the trump suit first"
      : "Available when trump is known";
    if (!available) {
      this.hide(this.arrangePanel);
      this.setArranging(false);
    }
  }

  setArranging(active: boolean) {
    this.arrangeButton.classList.toggle("active", active);
    const label = active ? "Finish arranging" : "Arrange cards";
    this.arrangeButton.setAttribute("aria-label", label);
    this.arrangeButton.title = label;
    this.arrangeButton.setAttribute("aria-expanded", "false");
    if (active) this.hide(this.arrangePanel);
  }

  setArrangementSelection(mode: ArrangementMode) {
    this.arrangePanel
      .querySelectorAll<HTMLButtonElement>("[data-arrangement-mode]")
      .forEach((button) => {
        const selected = button.dataset.arrangementMode === mode;
        button.classList.toggle("selected", selected);
        button.setAttribute("aria-checked", String(selected));
      });
  }

  private disarmLeaveMatch() {
    if (this.leaveArmTimer !== null) {
      window.clearTimeout(this.leaveArmTimer);
      this.leaveArmTimer = null;
    }
    this.leaveMatchButton.classList.remove("armed");
    this.leaveMatchButton.textContent = "leave match";
  }

  private show(el: HTMLElement) {
    el.classList.remove("hidden");
  }

  private hide(el: HTMLElement) {
    el.classList.add("hidden");
  }
}

function element(id: string): HTMLElement {
  const el = document.getElementById(id);
  if (!el) throw new Error(`UiOverlay: missing #${id}`);
  return el;
}

export function trumpRevealCaption(revealer: string | null): string {
  return revealer === null ? "Trump revealed" : `${revealer} revealed trump`;
}

// A WhatsApp link that opens a chat with the invite message ready to send.
export function whatsAppInvite(roomName: string): string {
  const text = `Come play 28 with me! Join my table "${roomName}": ${inviteLink(roomName)}`;
  return `https://wa.me/?text=${encodeURIComponent(text)}`;
}

// A shareable URL that drops a friend straight into this table. Dev-server
// params (?port/?server) ride along so local links keep working.
export function inviteLink(roomName: string): string {
  const params = new URLSearchParams();
  const current = new URLSearchParams(window.location.search);
  for (const key of ["server", "port"]) {
    const value = current.get(key);
    if (value) params.set(key, value);
  }
  params.set("join", roomName);
  return `${window.location.origin}${window.location.pathname}?${params.toString()}`;
}
