import { describe, expect, it } from "vitest";
import { gameReducer, initialGameModel } from "../game/GameModel";
import type { CardModel, GameAction, GameModel } from "../game/GameModel";
import { gathered, readingMs } from "./Announcer";
import { askedOf, cardName, handCardName, newsOf, tableWords } from "./spoken";

const card = (rank: CardModel["rank"], suit: CardModel["suit"]): CardModel => ({ id: `${suit}-${rank}`, rank, suit });
const TABLE: GameModel = {
  ...initialGameModel,
  phase: "playing",
  seatMembers: ["me", "a", "b", "c"],
  seatNames: ["Kay", "Ravi", "मीरा", "Anil"],
  hand: [card("J", "hearts"), card("7", "clubs"), card("K", "hearts")],
  bidWinner: 1,
  highBidder: 1,
  currentBid: 18,
  finalBid: 18,
};
const heard = (action: GameAction, before = TABLE) => newsOf(action, before, gameReducer(before, action))?.text ?? null;

it("names a card with its points", () => {
  expect(["J", "9", "A", "10", "K", "7"].map((rank) => cardName(card(rank as CardModel["rank"], "hearts")))).toEqual([
    "Jack of hearts, 3 points", "9 of hearts, 2 points", "Ace of hearts, 1 point", "10 of hearts, 1 point",
    "King of hearts", "7 of hearts",
  ]);
});

it("says which cards can't be played now, and why, only while it's our turn", () => {
  const asked: GameModel = { ...TABLE, pendingRequest: { kind: "play", firstSuit: "hearts", trumpSuit: null } };
  expect(asked.hand.map((held) => handCardName(asked, held))).toEqual([
    "Jack of hearts, 3 points", "7 of clubs, can't be played: must follow hearts", "King of hearts",
  ]);
  expect(handCardName(TABLE, TABLE.hand[1])).toBe("7 of clubs");
});

describe("what we are asked", () => {
  const asked = (pendingRequest: GameModel["pendingRequest"], rest: Partial<GameModel> = {}) =>
    askedOf({ ...TABLE, ...rest, pendingRequest });
  it("a bid", () => {
    expect(asked({ kind: "bid", minBid: 16 }, { bidsPlaced: 0, highBidder: null })).toBe("Your turn to bid. Bid 16 or more.");
    expect(asked({ kind: "bid", minBid: 19 }, { bidsPlaced: 2 })).toBe("Your turn to bid. Ravi holds 18. Bid 19 or more, or pass.");
  });
  it("a card", () => {
    expect(asked({ kind: "play", firstSuit: null, trumpSuit: null })).toBe("Your turn. You lead.");
    expect(asked({ kind: "play", firstSuit: "hearts", trumpSuit: null })).toBe("Your turn. Hearts led.");
    expect(asked({ kind: "play", firstSuit: "spades", trumpSuit: null })).toBe("Your turn. Spades led. You can reveal the trump.");
    expect(asked({ kind: "play", firstSuit: "spades", trumpSuit: "clubs", mustTrump: true })).toContain("Play a trump");
  });
});

describe("the table on request", () => {
  const words = (rest: Partial<GameModel>) => tableWords({ ...TABLE, ...rest }).join("\n");
  it("has the trick, the score, the bid and who holds it, and who sits where", () => {
    const text = words({ playedCards: [{ card: card("J", "spades"), playerIndex: 3 }], score: 5, theirScore: 1, matchUs: -1, activePlayer: 1 });
    for (const line of [
      "It is Ravi's turn.", "This trick: Anil, Jack of spades, 3 points.", "Bid: 18, by Ravi.",
      "This hand: you 5 points, them 1 point.", "Match: you minus 1, them 0. First to 6 wins.",
      "Your partner is मीरा. Ravi is on your right, Anil on your left.",
    ]) expect(text).toContain(line);
  });
  it("tells the trump only to those who know it", () => {
    expect(words({})).toContain("Trump: face down.");
    expect(words({ trumpSuit: "clubs" })).toContain("Trump: clubs, face down. Only you know it.");
    expect(words({ trumpSuit: "clubs", trumpExposed: true })).toContain("Trump: clubs.\n");
    expect(words({ finalBid: null })).toContain("Trump: not chosen yet.");
  });
});

describe("what is said as it happens", () => {
  it("names who did what, and leaves out what we just did ourselves", () => {
    expect(heard({ _tag: "BidPlaced", playerIndex: 1, bid: 17 })).toBe("Ravi bids 17.");
    expect(heard({ _tag: "BidPlaced", playerIndex: 2, bid: "pass" })).toBe("मीरा passes.");
    expect(heard({ _tag: "BidPlaced", playerIndex: 0, bid: 17 })).toBeNull();
    expect(heard({ _tag: "CardPlayed", card: card("9", "clubs"), playerIndex: 3 })).toBe("Anil: 9 of clubs.");
    expect(heard({ _tag: "CardPlayed", card: card("7", "clubs"), playerIndex: 0 })).toBeNull();
    expect(heard({ _tag: "TrickEnded", winner: 0, points: 1 })).toBe("You take the trick, 1 point.");
    expect(heard({ _tag: "TrickEnded", winner: 1, points: 0 })).toBe("Ravi takes the trick.");
    expect(heard({ _tag: "TrickEnded", winner: null, points: 0 })).toBe("The last trick has no points.");
  });
  it("never tells a trump we don't know", () => {
    const choosing: GameModel = { ...TABLE, phase: "choosing-trump" };
    expect(heard({ _tag: "TrumpSet", suit: null, exposed: false }, choosing)).toBe("The trump is chosen, face down.");
    expect(heard({ _tag: "TrumpSet", suit: "clubs", exposed: false }, choosing)).toBe("Trump is clubs. Only you know it.");
    expect(heard({ _tag: "TrumpRevealed", suit: "clubs", playerIndex: 2 })).toBe("मीरा revealed the trump: clubs.");
    expect(heard({ _tag: "TrumpRevealed", suit: "clubs", playerIndex: 2 }, { ...TABLE, trumpExposed: true })).toBeNull();
  });
  it("gives the results in words", () => {
    const counted: GameModel = { ...TABLE, phase: "hand-finished", score: 12, theirScore: 16 };
    expect(heard({ _tag: "HandResult", bidder: 1, bid: 18, made: false, us: 0, them: -1, target: 6 }, counted)).toBe(
      "Hand over. Ravi bid 18 and took 16: set. Match: you 0, them minus 1."
    );
    expect(heard({ _tag: "MatchOver", winner: "us", us: 2, them: 0, hands: 2 })).toBe("You win the match: you 2, them 0.");
  });
});

describe("saying it at a pace", () => {
  it("puts what has gathered in one go, in order", () => {
    expect(gathered([{ text: "Ravi: 9 of clubs.", minor: true }, { text: "Your turn" }])).toBe("Ravi: 9 of clubs. Your turn.");
  });
  it("leaves out the oldest cards when there is too much, and nothing else", () => {
    const cards = Array.from({ length: 12 }, (_, i) => ({ text: `Player ${i}: Queen of diamonds.`, minor: true }));
    const text = gathered([...cards, { text: "Ravi takes the trick." }]);
    expect(text.length).toBeLessThan(180);
    expect(text).toMatch(/^Player [5-9].*Player 11.*Ravi takes the trick\.$/);
  });
  it("waits longer after a longer piece, but never long", () => {
    expect(readingMs("Your turn.")).toBeLessThan(readingMs("Ravi takes the trick, 3 points."));
    expect(readingMs("x".repeat(500))).toBe(4_500);
  });
});
