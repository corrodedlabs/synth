import { describe, expect, it } from "vitest";
import {
  CardModel,
  GameModel,
  actingHostEmail,
  canExposeTrump,
  gameReducer,
  initialGameModel,
  isLegalPlay,
} from "./GameModel";

const card = (suit: CardModel["suit"], rank: CardModel["rank"]): CardModel => ({
  id: `${suit}-${rank}`,
  suit,
  rank,
});

const h8 = card("hearts", "8");
const hK = card("hearts", "K");
const c7 = card("clubs", "7");
const cJ = card("clubs", "J");
const s9 = card("spades", "9");

function playing(model: Partial<GameModel>): GameModel {
  return { ...initialGameModel, phase: "playing", ...model };
}

describe("isLegalPlay", () => {
  it("rejects everything when the server is not waiting on us", () => {
    const model = playing({ hand: [h8], pendingRequest: null });
    expect(isLegalPlay(model, h8)).toBe(false);
  });

  it("allows any card when leading", () => {
    const model = playing({
      hand: [h8, c7],
      pendingRequest: { kind: "play", firstSuit: null, trumpSuit: null },
    });
    expect(isLegalPlay(model, h8)).toBe(true);
    expect(isLegalPlay(model, c7)).toBe(true);
  });

  it("requires following suit while we hold the suit led", () => {
    const model = playing({
      hand: [hK, c7],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: null },
    });
    expect(isLegalPlay(model, hK)).toBe(true);
    expect(isLegalPlay(model, c7)).toBe(false);
  });

  it("never lets a trump excuse breaking suit", () => {
    const model = playing({
      hand: [hK, cJ],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: "clubs" },
    });
    expect(isLegalPlay(model, cJ)).toBe(false);
    expect(isLegalPlay(model, hK)).toBe(true);
  });

  it("allows anything once void in the suit led", () => {
    const model = playing({
      hand: [c7, s9],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: null },
    });
    expect(isLegalPlay(model, c7)).toBe(true);
    expect(isLegalPlay(model, s9)).toBe(true);
  });

  it("forces a trump right after we called for the exposure", () => {
    const model = playing({
      hand: [c7, s9],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: "clubs", mustTrump: true },
    });
    expect(isLegalPlay(model, c7)).toBe(true);
    expect(isLegalPlay(model, s9)).toBe(false);
  });

  it("lets the exposer discard when they hold no trump", () => {
    const model = playing({
      hand: [s9],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: "clubs", mustTrump: true },
    });
    expect(isLegalPlay(model, s9)).toBe(true);
  });
});

describe("canExposeTrump", () => {
  it("is offered only when we cannot follow suit and trump is hidden", () => {
    const base = playing({
      hand: [c7, s9],
      pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: null },
    });
    expect(canExposeTrump(base)).toBe(true);
    expect(canExposeTrump({ ...base, hand: [hK, c7] })).toBe(false); // can follow
    expect(canExposeTrump({ ...base, trumpExposed: true })).toBe(false);
    expect(
      canExposeTrump(
        playing({
          hand: [c7],
          pendingRequest: { kind: "play", firstSuit: null, trumpSuit: null },
        })
      )
    ).toBe(false); // leaders cannot call
  });
});

describe("actingHostEmail", () => {
  it("keeps the duty with the original (last) host while human", () => {
    expect(actingHostEmail(["bot-2", "bot-1", "guest@x", "host@x"])).toBe("host@x");
  });

  it("passes the duty to the first human when the host seat is botted", () => {
    expect(actingHostEmail(["bot-2", "guest@x", "other@x", "bot-7"])).toBe("guest@x");
  });

  it("is nobody at an all-bot table", () => {
    expect(actingHostEmail(["bot-1", "bot-2", "bot-3", "bot-4"])).toBeNull();
  });
});

describe("gameReducer", () => {
  it("reveals the trump suit to every table view before another play request", () => {
    const views = [
      playing({ trumpSuit: "clubs", trumpExposed: false }), // bidder already knows
      playing({ trumpSuit: null, trumpExposed: false }),
      playing({ trumpSuit: null, trumpExposed: false }),
      playing({ trumpSuit: null, trumpExposed: false }),
    ];
    const revealed = views.map((view, playerIndex) =>
      gameReducer(view, {
        _tag: "TrumpRevealed",
        suit: "clubs",
        playerIndex: playerIndex as 0 | 1 | 2 | 3,
      })
    );
    expect(revealed.every((model) => model.trumpSuit === "clubs")).toBe(true);
    expect(revealed.every((model) => model.trumpExposed)).toBe(true);
    expect(revealed.every((model) => model.pendingRequest === null)).toBe(true);
  });

  it("counts bids and passes through the auction", () => {
    let model = initialGameModel;
    model = gameReducer(model, { _tag: "BidPlaced", playerIndex: 1, bid: 17 });
    model = gameReducer(model, { _tag: "BidPlaced", playerIndex: 2, bid: "pass" });
    expect(model.bidsPlaced).toBe(2);
    expect(model.currentBid).toBe(17);
    // a pass leaves the bid with whoever made it
    expect(model.highBidder).toBe(1);
    model = gameReducer(model, { _tag: "HandReset" });
    expect(model.highBidder).toBeNull();
  });

  it("clears exactly one trick on TrickEnded, keeping an early next lead", () => {
    let model = playing({
      playedCards: [
        { card: h8, playerIndex: 1 },
        { card: hK, playerIndex: 2 },
        { card: s9, playerIndex: 3 },
        { card: c7, playerIndex: 0 },
        { card: cJ, playerIndex: 0 }, // already led to the next trick
      ],
    });
    model = gameReducer(model, { _tag: "TrickEnded", winner: 0, points: 2 });
    expect(model.playedCards).toEqual([{ card: cJ, playerIndex: 0 }]);
    expect(model.score).toBe(2);
    expect(model.tricks).toBe(1);
  });

  it("attributes trick points to the right team", () => {
    let model = playing({});
    model = gameReducer(model, { _tag: "TrickEnded", winner: 3, points: 5 });
    expect(model.score).toBe(0);
    expect(model.theirScore).toBe(5);
    expect(model.theirTricks).toBe(1);
  });

  it("resets everything when leaving a room mid-game", () => {
    const midGame = playing({
      hand: [h8],
      playedCards: [{ card: c7, playerIndex: 2 }],
      score: 9,
      trumpSuit: "clubs",
      trumpExposed: true,
      seatNames: ["a", "b", "c", "d"],
      matchUs: 4,
      matchThem: -2,
      handNumber: 5,
    });
    expect(gameReducer(midGame, { _tag: "RoomLeft" })).toEqual(initialGameModel);
  });

  it("pins raw seat identities with their public names", () => {
    const model = gameReducer(initialGameModel, {
      _tag: "SeatNamesSet",
      members: ["me@x", "bot-6", "friend@x", "bot-7"],
      names: ["Me", "Dev", "Friend", "Asha"],
    });
    expect(model.seatMembers).toEqual(["me@x", "bot-6", "friend@x", "bot-7"]);
    expect(model.seatNames).toEqual(["Me", "Dev", "Friend", "Asha"]);
  });

  it("wipes everything when the session dies (phase → idle)", () => {
    // a dropped socket mid-match: nothing of the hand may survive into a
    // game started later on a fresh session (the 20-card bug)
    const midGame = playing({
      hand: [h8, hK, c7],
      playedCards: [{ card: cJ, playerIndex: 1 }],
      score: 12,
      trumpSuit: "clubs",
      matchUs: 3,
      handNumber: 4,
    });
    expect(gameReducer(midGame, { _tag: "PhaseChanged", phase: "idle" })).toEqual(
      initialGameModel
    );
  });

  it("never carries cards into a freshly entered room", () => {
    const stale = playing({ hand: [h8, hK], playedCards: [{ card: c7, playerIndex: 3 }] });
    const lobby = gameReducer(stale, {
      _tag: "RoomEntered",
      roomName: "table",
      members: ["me@game.local"],
      isHost: true,
      target: 6,
    });
    expect(lobby.hand).toEqual([]);
    expect(lobby.playedCards).toEqual([]);
  });

  it("totals team points when a hand finishes", () => {
    const model = gameReducer(playing({}), {
      _tag: "HandFinished",
      points: [10, 6, 9, 3],
    });
    expect(model.phase).toBe("hand-finished");
    expect(model.score).toBe(19);
    expect(model.theirScore).toBe(9);
  });

  it("records the match score from a hand result", () => {
    const model = gameReducer(playing({}), {
      _tag: "HandResult",
      bidder: 1,
      bid: 17,
      made: false,
      us: 2,
      them: -2,
      target: 6,
    });
    expect(model.matchUs).toBe(2);
    expect(model.matchThem).toBe(-2);
    expect(model.matchTarget).toBe(6);
  });

  it("accumulates per-hand swings for the match-over chips", () => {
    // hand 1: we made +2; hand 2: they made +1 (a −1 swing for us)
    const afterHand1 = gameReducer(playing({}), {
      _tag: "HandResult", bidder: 0, bid: 20, made: true, us: 2, them: 0, target: 6,
    });
    const afterHand2 = gameReducer(afterHand1, {
      _tag: "HandResult", bidder: 1, bid: 16, made: true, us: 2, them: 1, target: 6,
    });
    expect(afterHand2.handResults).toEqual([2, -1]);
    // a restored snapshot re-announcing the same scores adds no chip
    const replayed = gameReducer(afterHand2, {
      _tag: "HandResult", bidder: 1, bid: 16, made: true, us: 2, them: 1, target: 6,
    });
    expect(replayed.handResults).toEqual([2, -1]);
  });

  it("resets the hand but preserves the room and the match on HandReset", () => {
    const betweenHands: GameModel = {
      ...initialGameModel,
      phase: "hand-finished",
      roomName: "table",
      members: ["a", "b", "c", "d"],
      isHost: true,
      seatNames: ["You", "b", "c", "d"],
      hand: [h8],
      playedCards: [{ card: c7, playerIndex: 2 }],
      activePlayer: 2,
      score: 19,
      tricks: 5,
      theirScore: 9,
      theirTricks: 3,
      currentBid: 21,
      bidsPlaced: 4,
      bidWinner: 1,
      finalBid: 21,
      trumpSuit: "clubs",
      trumpExposed: true,
      pendingRequest: { kind: "trump" },
      points: [10, 6, 9, 3],
      matchUs: 2,
      matchThem: -2,
      matchTarget: 6,
      handNumber: 3,
    };
    const model = gameReducer(betweenHands, { _tag: "HandReset" });
    expect(model).toEqual({
      ...initialGameModel,
      phase: "bidding",
      roomName: "table",
      members: ["a", "b", "c", "d"],
      isHost: true,
      seatNames: ["You", "b", "c", "d"],
      matchUs: 2,
      matchThem: -2,
      handNumber: 4,
    });
  });

  it("ends the match", () => {
    const model = gameReducer(
      { ...initialGameModel, phase: "hand-finished", matchUs: 4, matchThem: -2 },
      { _tag: "MatchOver", winner: "us", us: 6, them: -2, hands: 7 }
    );
    expect(model.phase).toBe("finished");
    expect(model.matchWinner).toBe("us");
    expect(model.matchUs).toBe(6);
    expect(model.matchThem).toBe(-2);
  });
});

describe("Play online search", () => {
  const searching = gameReducer(initialGameModel, { _tag: "SearchStarted" });

  it("starts with just us and no clock yet", () => {
    expect(searching.phase).toBe("searching");
    expect(searching.search).toEqual({ found: 1, names: [], members: [], secondsLeft: null });
  });

  it("takes the server's word on the group", () => {
    const next = gameReducer(searching, {
      _tag: "SearchUpdated",
      found: 2,
      names: ["Asha", "Birju"],
      members: ["asha-aaaaaa@game.local", "birju-bbbbbb@game.local"],
      secondsLeft: 15,
    });
    expect(next.search).toEqual({
      found: 2,
      names: ["Asha", "Birju"],
      members: ["asha-aaaaaa@game.local", "birju-bbbbbb@game.local"],
      secondsLeft: 15,
    });
  });

  it("ignores a status once the search is over", () => {
    const lobby = gameReducer(initialGameModel, {
      _tag: "RoomEntered",
      roomName: "r",
      members: ["a"],
      isHost: true,
    });
    const next = gameReducer(lobby, { _tag: "SearchUpdated", found: 2, names: [], members: [], secondsLeft: 3 });
    expect(next).toBe(lobby);
  });

  it("goes back to the start when the search ends", () => {
    expect(gameReducer(searching, { _tag: "SearchEnded" })).toEqual(initialGameModel);
  });

  it("leaves a match alone when a late end arrives", () => {
    const match = playing({});
    expect(gameReducer(match, { _tag: "SearchEnded" })).toBe(match);
  });

  it("marks an online match when the server seats us, and drops the search", () => {
    const seated = gameReducer(searching, {
      _tag: "RoomEntered",
      roomName: "Online match",
      members: ["bot-1", "b", "bot-2", "a"],
      isHost: false,
      target: 2,
      online: true,
    });
    expect(seated.phase).toBe("lobby");
    expect(seated.online).toBe(true);
    expect(seated.search).toBeNull();
    expect(seated.matchTarget).toBe(2);
    // and the first deal moves it on, as at any table
    const dealt = gameReducer(seated, { _tag: "HandDealt", cards: [h8] });
    expect(dealt.phase).toBe("bidding");
    expect(dealt.online).toBe(true);
  });

  it("a table we chose is not online", () => {
    const lobby = gameReducer(initialGameModel, {
      _tag: "RoomEntered",
      roomName: "r",
      members: ["a"],
      isHost: true,
    });
    expect(lobby.online).toBe(false);
  });
});
