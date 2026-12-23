export const SUITS = ["hearts", "diamonds", "clubs", "spades"] as const;
export const RANKS = ["J", "9", "A", "10", "K", "Q", "8", "7"] as const;

export type Suit = typeof SUITS[number];
export type Rank = typeof RANKS[number];
export type PlayerIndex = 0 | 1 | 2 | 3;

export interface CardModel {
  readonly id: string;
  readonly suit: Suit;
  readonly rank: Rank;
}

export interface PlayedCardModel {
  readonly card: CardModel;
  readonly playerIndex: PlayerIndex;
}

export type GamePhase =
  | "idle"
  | "connecting"
  | "searching" // Play online: waiting on the server to form a group
  | "lobby"
  | "bidding"
  | "choosing-trump"
  | "playing"
  | "hand-finished" // between hands: result up, waiting on the host's deal
  | "finished"; // the whole match is over

// What the server is currently waiting on from us.
export type PendingRequest =
  | { readonly kind: "bid"; readonly minBid: number }
  | { readonly kind: "trump" }
  | {
      readonly kind: "play";
      readonly firstSuit: Suit | null;
      readonly trumpSuit: Suit | null;
      // we just called for the exposure, so we must trump if we can
      readonly mustTrump?: boolean;
    };

// Play online's forming group, as the server last described it.
export interface SearchState {
  readonly found: number; // humans in the group, including us
  readonly names: readonly string[]; // as the server sent them
  readonly members: readonly string[]; // their member ids, same order; empty from older servers
  readonly secondsLeft: number | null; // null until the first status arrives
}

export interface GameModel {
  readonly phase: GamePhase;
  readonly search: SearchState | null;
  // An online match: the server seated us, so there is no lobby to show.
  readonly online: boolean;
  // Lobby state. Members are in *server* order (newest joiner first, host last).
  readonly roomName: string | null;
  readonly members: readonly string[];
  // Lobby seats in the match's seat order, null for an empty one. Absent until the server says.
  readonly lobbySeats?: readonly (string | null)[];
  // Members whose connection dropped: the server keeps their seats for a while.
  readonly lobbyAway?: readonly string[];
  readonly isHost: boolean;
  // Public identities by view index (0 = us), fixed once the hand is dealt.
  // The raw member ids stay available so the renderer can resolve avatars
  // without leaking the server's `bot-N` implementation names into the UI.
  readonly seatMembers: readonly string[] | null;
  readonly seatNames: readonly string[] | null;
  // All player indices in the model are *view* indices:
  // 0 = us (bottom), 1 = right, 2 = top (partner), 3 = left.
  readonly hand: readonly CardModel[];
  readonly playedCards: readonly PlayedCardModel[];
  readonly activePlayer: PlayerIndex | null;
  readonly score: number; // our team's card points
  readonly tricks: number; // our team's tricks
  readonly theirScore: number;
  readonly theirTricks: number;
  readonly currentBid: number;
  readonly bidsPlaced: number; // bids and passes seen this auction
  readonly highBidder: PlayerIndex | null; // who holds currentBid, once anyone has bid
  readonly bidWinner: PlayerIndex | null;
  readonly finalBid: number | null;
  readonly trumpSuit: Suit | null; // known if we chose it or after exposure
  readonly trumpExposed: boolean;
  readonly pendingRequest: PendingRequest | null;
  readonly points: readonly number[] | null; // by view index, set at hand end
  // Match state — survives between hands, cleared only on RoomLeft.
  readonly matchUs: number; // our team's game points
  readonly matchThem: number;
  readonly matchTarget: number;
  // per-hand swing from our side: +N when our score moved up, −N when
  // theirs did — the match-over panel renders these as chips
  readonly handResults: readonly number[];
  readonly handNumber: number;
  readonly handsWon: number | null; // by our side in this match, as the server counts; null when it can't say
  readonly matchWinner: "us" | "them" | null;
}

export type GameAction =
  | { readonly _tag: "PhaseChanged"; readonly phase: GamePhase }
  | {
      readonly _tag: "RoomEntered";
      readonly roomName: string;
      readonly members: readonly string[];
      readonly isHost: boolean;
      readonly target?: number; // what this table plays to, when known
      readonly online?: boolean; // seated by Play online, not at a table we chose
    }
  | {
      readonly _tag: "MembersChanged";
      readonly members: readonly string[];
      readonly target?: number;
      readonly seats?: readonly (string | null)[];
      readonly away?: readonly string[];
    }
  | { readonly _tag: "RoomLeft" }
  | { readonly _tag: "SearchStarted" }
  | {
      readonly _tag: "SearchUpdated";
      readonly found: number;
      readonly names: readonly string[];
      readonly members: readonly string[];
      readonly secondsLeft: number;
    }
  | { readonly _tag: "SearchEnded" }
  | {
      // players' names are known, or new; names: the seats', once there are any
      readonly _tag: "NamesChanged";
      readonly names: readonly string[] | null;
    }
  | {
      readonly _tag: "SeatNamesSet";
      readonly members: readonly string[];
      readonly names: readonly string[];
    }
  | { readonly _tag: "HandDealt"; readonly cards: readonly CardModel[] }
  | { readonly _tag: "CardPlayed"; readonly card: CardModel; readonly playerIndex: PlayerIndex }
  | { readonly _tag: "ActivePlayerChanged"; readonly playerIndex: PlayerIndex | null }
  | { readonly _tag: "TrickScored"; readonly scoreDelta: number; readonly tricksDelta: number }
  | { readonly _tag: "BidPlaced"; readonly playerIndex: PlayerIndex; readonly bid: number | "pass" }
  | { readonly _tag: "BidWon"; readonly playerIndex: PlayerIndex; readonly bid: number }
  | { readonly _tag: "TrumpSet"; readonly suit: Suit | null; readonly exposed: boolean }
  | { readonly _tag: "TrumpRevealed"; readonly suit: Suit; readonly playerIndex: PlayerIndex }
  | { readonly _tag: "RequestReceived"; readonly request: PendingRequest }
  | { readonly _tag: "RequestCleared" }
  | { readonly _tag: "TrickCleared" }
  | {
      readonly _tag: "TrickEnded";
      readonly winner: PlayerIndex | null;
      readonly points: number;
    }
  | { readonly _tag: "HandFinished"; readonly points: readonly number[] }
  | {
      // game points after a hand (already translated to our perspective)
      readonly _tag: "HandResult";
      readonly bidder: PlayerIndex;
      readonly bid: number;
      readonly made: boolean;
      readonly us: number;
      readonly them: number;
      readonly target: number;
      // what the hand did to the bidding side's score, as the server has it
      readonly delta?: number;
      readonly handsWon?: number | null;
    }
  | { readonly _tag: "HandReset" } // next hand is being dealt
  | {
      readonly _tag: "MatchOver";
      readonly winner: "us" | "them";
      readonly us: number;
      readonly them: number;
      readonly hands: number;
      readonly handsWon?: number | null;
    }
  // a reconnect: the session rebuilds the entire model from the server's
  // mid-match snapshot and swaps it in wholesale
  | { readonly _tag: "SnapshotRestored"; readonly model: GameModel };

export const initialGameModel: GameModel = {
  phase: "idle",
  search: null,
  online: false,
  roomName: null,
  members: [],
  isHost: false,
  seatMembers: null,
  seatNames: null,
  hand: [],
  playedCards: [],
  activePlayer: null,
  score: 0,
  tricks: 0,
  theirScore: 0,
  theirTricks: 0,
  currentBid: 16,
  bidsPlaced: 0,
  highBidder: null,
  bidWinner: null,
  finalBid: null,
  trumpSuit: null,
  trumpExposed: false,
  pendingRequest: null,
  points: null,
  matchUs: 0,
  matchThem: 0,
  matchTarget: 6,
  handResults: [],
  handNumber: 1,
  handsWon: null,
  matchWinner: null,
};

export function gameReducer(state: GameModel, action: GameAction): GameModel {
  switch (action._tag) {
    case "PhaseChanged":
      // idle means the session died (socket drop, connect failure, server
      // gone): wipe everything so a stale hand can never leak into a game
      // started later on a fresh session
      return action.phase === "idle"
        ? initialGameModel
        : { ...state, phase: action.phase };

    case "RoomEntered":
      return {
        ...state,
        phase: "lobby",
        roomName: action.roomName,
        members: action.members,
        isHost: action.isHost,
        // a fresh table never inherits cards from a previous life
        hand: [],
        playedCards: [],
        matchTarget: action.target ?? state.matchTarget,
        handResults: [],
        handsWon: null,
        search: null,
        online: action.online ?? false,
      };

    case "MembersChanged":
      return {
        ...state,
        members: action.members,
        matchTarget: action.target ?? state.matchTarget,
        lobbySeats: action.seats ?? state.lobbySeats,
        lobbyAway: action.away ?? [],
      };

    case "RoomLeft":
      // back to the start screen — also wipes any in-progress game state
      // (hand, trick, scores) so an aborted game leaves nothing behind
      return initialGameModel;

    case "SearchStarted":
      return { ...initialGameModel, phase: "searching", search: { found: 1, names: [], members: [], secondsLeft: null } };

    case "SearchUpdated":
      // a status that arrives after we stopped searching changes nothing
      if (state.phase !== "searching") return state;
      return {
        ...state,
        search: {
          found: action.found,
          names: action.names,
          members: action.members,
          secondsLeft: action.secondsLeft,
        },
      };

    case "SearchEnded":
      return state.phase === "searching" ? initialGameModel : state;

    case "NamesChanged":
      return { ...state, seatNames: action.names };

    case "SeatNamesSet":
      return { ...state, seatMembers: action.members, seatNames: action.names };

    case "HandDealt":
      return {
        ...state,
        // the first deal moves us from the lobby into the game
        phase: state.phase === "lobby" ? "bidding" : state.phase,
        hand: [...state.hand, ...action.cards],
      };

    case "CardPlayed":
      return {
        ...state,
        hand: state.hand.filter((card) => card.id !== action.card.id),
        playedCards: [
          ...state.playedCards,
          {
            card: action.card,
            playerIndex: action.playerIndex,
          },
        ],
      };

    case "ActivePlayerChanged":
      return {
        ...state,
        activePlayer: action.playerIndex,
      };

    case "TrickScored":
      return {
        ...state,
        score: state.score + action.scoreDelta,
        tricks: state.tricks + action.tricksDelta,
      };

    case "BidPlaced":
      return {
        ...state,
        currentBid: action.bid === "pass" ? state.currentBid : action.bid,
        bidsPlaced: state.bidsPlaced + 1,
        highBidder: action.bid === "pass" ? state.highBidder : action.playerIndex,
      };

    case "BidWon":
      return {
        ...state,
        bidWinner: action.playerIndex,
        finalBid: action.bid,
        phase: "choosing-trump",
      };

    case "TrumpSet":
      return {
        ...state,
        trumpSuit: action.suit ?? state.trumpSuit,
        trumpExposed: action.exposed || state.trumpExposed,
        phase: state.phase === "choosing-trump" ? "playing" : state.phase,
      };

    case "TrumpRevealed":
      return {
        ...state,
        trumpSuit: action.suit,
        trumpExposed: true,
        phase: state.phase === "choosing-trump" ? "playing" : state.phase,
      };

    case "RequestReceived":
      return { ...state, pendingRequest: action.request };

    case "RequestCleared":
      return { ...state, pendingRequest: null };

    case "TrickCleared":
      return { ...state, playedCards: [] };

    case "TrickEnded": {
      const ours = action.winner === 0 || action.winner === 2;
      return {
        ...state,
        // only the completed trick leaves the table — a card already led to
        // the next trick (possible at bot speed) must survive
        playedCards: state.playedCards.slice(4),
        score: ours ? state.score + action.points : state.score,
        tricks: ours ? state.tricks + 1 : state.tricks,
        theirScore: !ours && action.winner !== null ? state.theirScore + action.points : state.theirScore,
        theirTricks: !ours && action.winner !== null ? state.theirTricks + 1 : state.theirTricks,
      };
    }

    case "HandFinished":
      return {
        ...state,
        phase: "hand-finished",
        points: action.points,
        score: action.points[0] + action.points[2],
        theirScore: action.points[1] + action.points[3],
        activePlayer: null,
        pendingRequest: null,
      };

    case "HandResult": {
      // exactly one team's score moves per hand; a zero swing is a restored
      // snapshot re-announcing a hand already counted
      const swing = action.us - state.matchUs - (action.them - state.matchThem);
      return {
        ...state,
        matchUs: action.us,
        matchThem: action.them,
        matchTarget: action.target,
        handsWon: action.handsWon ?? null,
        handResults: swing === 0 ? state.handResults : [...state.handResults, swing],
      };
    }

    case "HandReset":
      // everything a single hand owns goes back to its initial value;
      // the room, the seats, and the match score live on
      return {
        ...state,
        phase: "bidding",
        hand: [],
        playedCards: [],
        activePlayer: null,
        score: 0,
        tricks: 0,
        theirScore: 0,
        theirTricks: 0,
        currentBid: 16,
        bidsPlaced: 0,
        highBidder: null,
        bidWinner: null,
        finalBid: null,
        trumpSuit: null,
        trumpExposed: false,
        pendingRequest: null,
        points: null,
        handNumber: state.handNumber + 1,
      };

    case "MatchOver":
      return {
        ...state,
        phase: "finished",
        matchWinner: action.winner,
        handsWon: action.handsWon ?? null,
        matchUs: action.us,
        matchThem: action.them,
        activePlayer: null,
        pendingRequest: null,
      };

    case "SnapshotRestored":
      return action.model;
  }
}

// Mirrors the play rules in game.rkt — used only as a UX guard; the server
// remains the authority. Follow suit if you can; trumping never excuses
// breaking suit. After calling for the exposure you must trump if able.
export function isLegalPlay(model: GameModel, card: CardModel): boolean {
  const request = model.pendingRequest;
  if (!request || request.kind !== "play") return false;
  if (
    request.mustTrump &&
    request.trumpSuit !== null &&
    model.hand.some((handCard) => handCard.suit === request.trumpSuit)
  ) {
    return card.suit === request.trumpSuit;
  }
  if (request.firstSuit === null) return true;
  if (card.suit === request.firstSuit) return true;
  return !model.hand.some((handCard) => handCard.suit === request.firstSuit);
}

const SUIT_LABEL: Record<Suit, string> = {
  spades: "♠ Spades",
  hearts: "♥ Hearts",
  diamonds: "♦ Diamonds",
  clubs: "♣ Clubs",
};

// Brief one-line explanation when a player taps an unplayable card.
export function unplayableReason(model: GameModel): string | null {
  if (model.phase !== "playing") return null;
  const request = model.pendingRequest;
  if (!request || request.kind !== "play") return "Wait for your turn";
  if (
    request.mustTrump &&
    request.trumpSuit !== null &&
    model.hand.some((handCard) => handCard.suit === request.trumpSuit)
  ) {
    return `Must play ${SUIT_LABEL[request.trumpSuit]} trump`;
  }
  if (
    request.firstSuit !== null &&
    model.hand.some((handCard) => handCard.suit === request.firstSuit)
  ) {
    return `Must follow ${SUIT_LABEL[request.firstSuit]}`;
  }
  return "Can't play this card";
}

// Host duties mid-match (the between-hands deal button) belong to the
// original host — the last member in seat order — while their seat is
// still human; a botted host seat passes the duty to the first human.
// Mirrors the server's acting-host.
export function actingHostEmail(members: readonly string[]): string | null {
  const isHuman = (member: string) => !/^bot-\d+$/.test(member);
  const last = members[members.length - 1];
  if (last !== undefined && isHuman(last)) return last;
  return members.find(isHuman) ?? null;
}

// Expose-trump is offered when we cannot follow suit and trump is still hidden.
export function canExposeTrump(model: GameModel): boolean {
  const request = model.pendingRequest;
  if (!request || request.kind !== "play") return false;
  if (model.trumpExposed || request.trumpSuit !== null) return false;
  if (request.firstSuit === null) return false;
  return !model.hand.some((handCard) => handCard.suit === request.firstSuit);
}
