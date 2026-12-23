import {
  canExposeTrump,
  isLegalPlay,
  unplayableReason,
} from "../game/GameModel";
import type { CardModel, GameAction, GameModel, PlayerIndex, Rank } from "../game/GameModel";
import { memberDisplayName } from "./PlayerProfile";

// The table in words, for people who play by ear: what a screen reader says as things happen, and what it finds
// when it is asked. All of it comes from the model, so nothing is told here that the player may not know.

const RANK_NAMES: Partial<Record<Rank, string>> = { J: "Jack", Q: "Queen", K: "King", A: "Ace" };
const CARD_POINTS: Partial<Record<Rank, number>> = { J: 3, "9": 2, A: 1, "10": 1 };

// A minus sign is often left out when read aloud.
const spokenNumber = (value: number) => (value < 0 ? `minus ${-value}` : String(value));
const points = (count: number) => `${count} point${count === 1 ? "" : "s"}`;
const capital = (text: string) => text.slice(0, 1).toUpperCase() + text.slice(1);

export const cardWords = ({ rank, suit }: CardModel) => `${RANK_NAMES[rank] ?? rank} of ${suit}`;

// "Jack of hearts, 3 points"; a card that is worth nothing has only its name.
export function cardName(card: CardModel): string {
  const worth = CARD_POINTS[card.rank];
  return worth ? `${cardWords(card)}, ${points(worth)}` : cardWords(card);
}

const inWords = (reason: string) => reason.replace(/[♠♥♦♣]\s*/g, "").toLowerCase();

// The name of a card in the hand. On our turn, one that can't be played says why.
export function handCardName(model: GameModel, card: CardModel): string {
  if (model.pendingRequest?.kind !== "play" || isLegalPlay(model, card)) return cardName(card);
  return `${cardName(card)}, can't be played: ${inWords(unplayableReason(model) ?? "not now")}`;
}

export function whyNot(model: GameModel): string {
  const reason = unplayableReason(model);
  return reason ? capital(inWords(reason)) : "You can't play a card yet";
}

const SIDES = ["You", "The player on your right", "Your partner", "The player on your left"] as const;

const nameOf = (model: GameModel, seat: PlayerIndex) => (seat === 0 ? "You" : (model.seatNames?.[seat] ?? SIDES[seat]));

// "You take", "Ravi takes"
const does = (model: GameModel, seat: PlayerIndex, you: string, they: string) =>
  `${nameOf(model, seat)} ${seat === 0 ? you : they}`;

// What we are asked for, with what it takes to answer; null when it's nothing.
export function askedOf(model: GameModel): string | null {
  const request = model.pendingRequest;
  switch (request?.kind) {
    case "bid": {
      const holder = model.highBidder;
      const held = holder === null ? "" : ` ${does(model, holder, "hold", "holds")} ${model.currentBid}.`;
      return `Your turn to bid.${held} Bid ${request.minBid} or more${model.bidsPlaced === 0 ? "" : ", or pass"}.`;
    }
    case "trump":
      return "You won the bid. Choose the trump.";
    case "play": {
      const led = request.firstSuit === null ? " You lead." : ` ${capital(request.firstSuit)} led.`;
      const trump = request.mustTrump ? " Play a trump if you have one." : "";
      const reveal = canExposeTrump(model) ? " You can reveal the trump." : "";
      return `Your turn.${led}${trump}${reveal}`;
    }
    default:
      return null;
  }
}

function trumpWords(model: GameModel): string {
  if (model.finalBid === null) return "Trump: not chosen yet.";
  if (model.trumpSuit === null) return model.phase === "choosing-trump" ? "Trump: not known yet." : "Trump: face down.";
  return model.trumpExposed ? `Trump: ${model.trumpSuit}.` : `Trump: ${model.trumpSuit}, face down. Only you know it.`;
}

function matchWords(model: GameModel): string {
  return `you ${spokenNumber(model.matchUs)}, them ${spokenNumber(model.matchThem)}`;
}

function seatsWords(model: GameModel): string {
  return `Your partner is ${nameOf(model, 2)}. ${nameOf(model, 1)} is on your right, ${nameOf(model, 3)} on your left.`;
}

function turnWords(model: GameModel): string {
  const asked = askedOf(model);
  if (asked) return asked;
  if (model.phase === "hand-finished") return "The hand is over.";
  if (model.phase === "finished") return "The match is over.";
  if (model.activePlayer === null || model.activePlayer === 0) return "Wait for your turn.";
  return `It is ${nameOf(model, model.activePlayer)}'s turn.`;
}

// What the table shows a player who can see it, line by line.
export function tableWords(model: GameModel): readonly string[] {
  const trick = model.playedCards.map(({ card, playerIndex }) => `${nameOf(model, playerIndex)}, ${cardName(card)}`);
  const bid =
    model.finalBid !== null && model.bidWinner !== null
      ? `Bid: ${model.finalBid}, by ${model.bidWinner === 0 ? "you" : nameOf(model, model.bidWinner)}.`
      : model.highBidder !== null
        ? `Bid: ${does(model, model.highBidder, "hold", "holds")} ${model.currentBid}.`
        : "Bid: none yet.";
  return [
    turnWords(model),
    trick.length > 0 ? `This trick: ${trick.join("; ")}.` : "No cards on the table.",
    bid,
    trumpWords(model),
    `This hand: you ${points(model.score)}, them ${points(model.theirScore)}.`,
    `Tricks: you ${model.tricks}, them ${model.theirTricks}.`,
    `Match: ${matchWords(model)}. First to ${model.matchTarget} wins.`,
    seatsWords(model),
  ];
}

// The bid and the trump, as one line.
export function contractWords(model: GameModel): string {
  const [, , bid, trump] = tableWords(model);
  return `${bid} ${trump}`;
}

export interface News {
  readonly text: string;
  // left out when things happen faster than they can be read
  readonly minor?: boolean;
  // asks us for something: not worth saying any more once it's answered
  readonly ask?: boolean;
}

function lobbyNews(before: GameModel, after: GameModel): string | null {
  const name = (member: string) => memberDisplayName(member, after.members);
  const were = before.members;
  const news = [
    ...after.members.filter((member) => !were.includes(member)).map((member) => `${name(member)} sat down.`),
    ...were.filter((member) => !after.members.includes(member)).map((member) => `${memberDisplayName(member, were)} left.`),
  ];
  const moved = news.length > 0;
  const wasAway = before.lobbyAway ?? [];
  const away = after.lobbyAway ?? [];
  for (const member of after.members) {
    if (away.includes(member) && !wasAway.includes(member)) news.push(`${name(member)} is away.`);
    if (!away.includes(member) && wasAway.includes(member)) news.push(`${name(member)} is back.`);
  }
  if (moved) news.push(after.members.length === 4 ? "All seats are taken." : `${after.members.length} of 4 seats are taken.`);
  return news.length > 0 ? news.join(" ") : null;
}

// What to say about something that just happened; null for what needs no words, or is told elsewhere.
export function newsOf(action: GameAction, before: GameModel, after: GameModel): News | null {
  const say = (text: string | null): News | null => (text === null ? null : { text });
  switch (action._tag) {
    case "RoomEntered":
      return say(
        after.online
          ? "Your table is ready."
          : `${after.isHost ? "You are hosting this table" : "You are at the table"}. ${after.members.length} of 4 seats are taken.`
      );
    case "MembersChanged":
      return after.phase === "lobby" && !after.online ? say(lobbyNews(before, after)) : null;
    case "HandDealt": {
      const first = before.hand.length === 0;
      const seats = first && after.handNumber === 1 ? `${seatsWords(after)} ` : "";
      return say(`${seats}${first ? "Your first cards" : "Your last cards"}: ${action.cards.map(cardWords).join(", ")}.`);
    }
    case "BidPlaced":
      if (action.playerIndex === 0) return null;
      return say(`${nameOf(after, action.playerIndex)} ${action.bid === "pass" ? "passes" : `bids ${action.bid}`}.`);
    case "BidWon":
      if (action.playerIndex === 0) return null; // said when we are asked for the trump
      return say(`${nameOf(after, action.playerIndex)} won the bid at ${action.bid}.`);
    case "TrumpSet":
      if (after.trumpExposed) return before.trumpExposed ? null : say(`Trump is ${after.trumpSuit}.`);
      if (after.trumpSuit === null) return before.phase === "choosing-trump" ? say("The trump is chosen, face down.") : null;
      return before.trumpSuit === null ? say(`Trump is ${after.trumpSuit}. Only you know it.`) : null;
    case "TrumpRevealed":
      return before.trumpExposed ? null : say(`${nameOf(after, action.playerIndex)} revealed the trump: ${action.suit}.`);
    case "CardPlayed":
      if (action.playerIndex === 0) return null;
      return { text: `${nameOf(after, action.playerIndex)}: ${cardWords(action.card)}.`, minor: true };
    case "TrickEnded":
      // the server names no winner of a hand's last trick, and one without points can't be worked out
      if (action.winner === null) return action.points === 0 ? say("The last trick has no points.") : null;
      return say(`${does(after, action.winner, "take", "takes")} the trick${action.points > 0 ? `, ${points(action.points)}` : ""}.`);
    case "RequestReceived":
      return { text: askedOf(after) ?? "", ask: true };
    case "HandResult": {
      const { bidder, bid, made } = action;
      const took = bidder === 0 || bidder === 2 ? after.score : after.theirScore;
      return say(
        `Hand over. ${nameOf(after, bidder)} bid ${bid} and took ${took}: ${made ? "made" : "set"}. ` +
          `Match: ${matchWords(after)}.`
      );
    }
    case "MatchOver":
      return say(`${action.winner === "us" ? "You win the match" : "You lost the match"}: ${matchWords(after)}.`);
    case "SnapshotRestored": {
      const { phase } = after;
      return phase === "finished" || phase === "hand-finished" ? null : say(`You are at the table. ${trumpWords(after)}`);
    }
    default:
      return null;
  }
}
