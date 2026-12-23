import type { StandingsData, StandingsRow, TableState } from "../net/protocol";
// The score HUD, the result wording and the lobby seating as plain data, with
// no DOM in sight, so the awkward cases (a negative score, a table to 2, a
// seat nobody has taken yet) can be tested directly.

const MINUS = "−";
// More pips than this stop reading as a row of points on a phone.
const MAX_PIPS = 12;

export function scoreText(value: number): string {
  return value < 0 ? `${MINUS}${-value}` : String(value);
}

export function signedText(value: number): string {
  if (value === 0) return "0";
  return value > 0 ? `+${value}` : `${MINUS}${-value}`;
}

// Mirrors game.rkt match-winner: +target wins, or -target busts when target > 0.
export function isMatchDecided(us: number, them: number, target: number): boolean {
  if (us >= target || them >= target) return true;
  return target > 0 && (us <= -target || them <= -target);
}

// Mirrors storage.rkt standings bonus constants (Quick +10, Classic +15, 2+ humans +5).
export function matchWinBonus(target: number, humans: number): number {
  return (target >= 6 ? 15 : 10) + (humans >= 2 ? 5 : 0);
}

export function countHumanMembers(members: readonly string[]): number {
  return members.filter((m) => !/^bot-\d+$/.test(m)).length;
}

export function matchGoalNote(
  us: number,
  them: number,
  target: number,
  winBonus?: number
): { readonly text: string; readonly urgent: boolean } {
  const bonus = winBonus && winBonus > 0 ? ` (+${winBonus} pts)` : "";
  if (target - us === 1) return { text: `1 to win${bonus}`, urgent: true };
  if (target > 0 && them <= -(target - 1)) {
    return { text: `Set them to win${bonus}`, urgent: true };
  }
  if (target > 0 && us <= -(target - 1)) {
    return { text: `On the brink (${MINUS}${target} busts)`, urgent: true };
  }
  return {
    text: winBonus && winBonus > 0 ? `±${target} · win for +${winBonus} pts` : `+${target} wins · ${MINUS}${target} busts`,
    urgent: false,
  };
}

export function bustReasonNote(us: number, them: number, target: number): string {
  if (target <= 0) return "";
  if (them <= -target) return `They busted at ${scoreText(them)} — you win!`;
  if (us <= -target) return `Busted at ${scoreText(us)}`;
  return "";
}

export function matchPointsEarned(
  weWon: boolean,
  handsWon: number,
  target: number,
  humans: number
): number {
  return handsWon * 2 + (weWon ? matchWinBonus(target, humans) : 0);
}

export interface MatchStandingsCardData {
  readonly rank: number;
  readonly named: boolean;
  readonly weeklyPoints: number;
  readonly earnedPts: number;
  readonly progress: number;
  readonly goalLabel: string;
  readonly neighbors: readonly StandingsRow[];
}

export function matchStandingsCard(
  data: StandingsData,
  earnedPts: number
): MatchStandingsCardData {
  const { you, rows } = data;
  const named = you.named;
  const rank = named ? you.rank : 0;
  let progress = 1;
  let goalLabel = "Leading this week ✦";
  let neighbors: readonly StandingsRow[] = [];

  if (named && rank > 0) {
    const idx = rows.findIndex((r) => r.isYou || r.rank === rank);
    if (rank === 1) {
      progress = 1;
      goalLabel = "Leading this week ✦";
    } else {
      const above = idx > 0 ? rows[idx - 1] : rows.find((r) => r.rank === rank - 1);
      if (above) {
        const gap = Math.max(1, above.points - you.points);
        progress = Math.max(0.1, Math.min(1, you.points / Math.max(1, above.points)));
        goalLabel = `${gap} pts to #${above.rank} ${above.name}`;
      } else {
        progress = 0.5;
        goalLabel = `Rank #${rank} this week`;
      }
    }
    if (idx >= 0) {
      const start = Math.max(0, Math.min(idx - 1, rows.length - 3));
      neighbors = rows.slice(start, start + 3);
    } else {
      neighbors = rows.slice(0, 3);
    }
  } else {
    const potentialRank = rows.filter((r) => r.points > you.points).length + 1;
    const above = potentialRank > 1 ? rows[potentialRank - 2] : undefined;
    progress = above
      ? Math.max(0.1, Math.min(1, you.points / Math.max(1, above.points)))
      : you.points > 0
        ? 1
        : 0.15;
    goalLabel = `${named ? "Win a hand" : "Save a name"} to claim #${potentialRank}`;
    neighbors = rows.slice(0, 2);
  }

  return {
    rank,
    named,
    weeklyPoints: you.points,
    earnedPts,
    progress,
    goalLabel,
    neighbors,
  };
}

export interface PipRow {
  readonly total: number;
  readonly filled: number;
  // A pip can't say "below nothing" or "past the end". The number is always
  // there, in its own column, so the rows stay lined up when a score goes negative.
  readonly number: string;
}

export function pipRow(score: number, target: number): PipRow {
  const goal = Number.isFinite(target) && target >= 1 ? Math.floor(target) : 1;
  const total = Math.min(goal, MAX_PIPS);
  const clamped = Math.max(0, Math.min(score, goal));
  const filled = goal <= MAX_PIPS ? clamped : Math.round((clamped / goal) * total);
  return { total, filled, number: scoreText(score) };
}

// There are 28 card points in a hand: the line runs 0 to 28 and never past it.
export const HAND_POINTS = 28;

export function lineFraction(points: number): number {
  return Math.max(0, Math.min(points / HAND_POINTS, 1));
}

export interface HandProgressView {
  readonly ourGoal: number;
  readonly theirGoal: number;
  readonly ourClinched: boolean;
  readonly theirClinched: boolean;
  // Position of the dividing line from the left (0..1): our bid sits at bid/28,
  // while their bid sits at (28 - bid)/28 so crossing from either side decides the hand.
  readonly notchFraction: number;
}

export function handProgress(
  ourPoints: number,
  theirPoints: number,
  bid: number | null,
  bidIsOurs: boolean
): HandProgressView | null {
  if (bid === null) return null;
  const ourGoal = bidIsOurs ? bid : HAND_POINTS + 1 - bid;
  const theirGoal = bidIsOurs ? HAND_POINTS + 1 - bid : bid;
  return {
    ourGoal,
    theirGoal,
    ourClinched: ourPoints >= ourGoal,
    theirClinched: theirPoints >= theirGoal,
    notchFraction: lineFraction(bidIsOurs ? bid : HAND_POINTS - bid),
  };
}

export function progressLabel(
  ourPoints: number,
  theirPoints: number,
  bid: number | null,
  bidIsOurs: boolean
): string {
  const progress = handProgress(ourPoints, theirPoints, bid, bidIsOurs);
  if (progress === null) return "";
  return `You ${ourPoints}/${progress.ourGoal} · Them ${theirPoints}/${progress.theirGoal}`;
}

// Whose the bid is, for the small caption under the contract.
export function bidOwnerLabel(bidder: number | null, name: string | null): string {
  if (bidder === null) return "";
  if (bidder === 0) return "your bid";
  return name ? `${name}'s bid` : "their bid";
}

// handResults holds the swing from our side (+N when our score moved up, −N
// when theirs did), and only the bidding side's score ever moves. Turn that
// back into what happened to the bidders. A restored snapshot re-announces a
// hand already counted with a swing of 0: there is no change to report.
export function bidderDelta(swing: number, bidderIsOurs: boolean): number | null {
  if (swing === 0) return null;
  return bidderIsOurs ? swing : -swing;
}

export interface HandResultCopy {
  readonly seal: "MADE" | "SET";
  readonly detail: string;
  readonly points: string | null;
}

export function handResultCopy(result: {
  readonly bidderName: string;
  readonly bid: number;
  readonly took: number;
  readonly made: boolean;
  readonly delta: number | null;
  readonly bidderIsOurs: boolean;
}): HandResultCopy {
  const { bidderName, bid, took, made, delta, bidderIsOurs } = result;
  const points =
    delta === null ? null : bidderIsOurs ? signedText(delta) : `${signedText(delta)} to them`;
  return {
    seal: made ? "MADE" : "SET",
    detail: `${bidderName} bid ${bid} and took ${took}`,
    points,
  };
}

export type ViewSeat = 0 | 1 | 2 | 3;

export interface LobbySeat {
  readonly view: ViewSeat;
  readonly member: string | null;
  // the seat the next arrival will sit in
  readonly next: boolean;
  // the seat's number at the table, to ask for it by; absent before the server has seated anyone
  readonly seat?: number;
}

// The server keeps members newest first with the host last, and seats them in
// that order when the match starts. Every later arrival pushes everyone along
// by one, so where a member sits relative to us never changes: it depends only
// on the gap between the two positions in the list. That lets the lobby show
// the same seats the deal will use.
export function lobbySeats(
  members: readonly string[],
  self: string,
  tableSeats?: readonly (string | null)[]
): readonly LobbySeat[] {
  // The server's own seating, once it has sent one: empty seats can be asked for by number.
  if (tableSeats && tableSeats.length === 4) {
    const mine = Math.max(0, tableSeats.indexOf(self));
    return [0, 1, 2, 3].map((view) => {
      const seat = (mine + view) % 4;
      return { view: view as ViewSeat, member: tableSeats[seat] ?? null, next: false, seat };
    });
  }
  const count = Math.min(members.length, 4);
  const found = members.indexOf(self);
  const mine = found >= 0 ? found : Math.max(0, count - 1);
  const seats: (string | null)[] = [null, null, null, null];
  members.slice(0, 4).forEach((member, position) => {
    seats[(position - mine + 8) % 4] = member;
  });
  // A newcomer goes to the front of the list, which also moves us back one.
  const nextView = count < 4 ? (0 - (mine + 1) + 8) % 4 : -1;
  return seats.map((member, view) => ({
    view: view as ViewSeat,
    member,
    next: view === nextView,
  }));
}

// The search screen's four seats: us at the bottom, then whoever the server
// has found, across the table first. Its names may or may not include ours, so
// one name that is ours is taken out; selfNames are the spellings we might go
// by (what we typed first, then the name the server makes from our id).
// members are the same people's ids in the same order, when the server sends
// them: with our own id among them, that is how we find ourselves.
export interface SearchSeat {
  readonly view: ViewSeat;
  readonly name: string | null; // null: nobody yet
  readonly member: string | null; // their member id, when known
  readonly self: boolean;
}

const FOUND_VIEWS: readonly ViewSeat[] = [2, 1, 3];

export function searchSeats(
  found: number,
  names: readonly string[],
  selfNames: readonly string[],
  members: readonly string[] = [],
  selfMember: string | null = null
): readonly SearchSeat[] {
  const paired = members.length === names.length;
  const others = names.map((name, index) => ({ name, member: paired ? members[index] : null }));
  const mine = selfNames.map((name) => name.trim().toLowerCase());
  const byId = selfMember === null ? -1 : others.findIndex((other) => other.member === selfMember);
  const ours = byId >= 0 ? byId : others.findIndex((other) => mine.includes(other.name.trim().toLowerCase()));
  if (ours >= 0 && others.length >= found) others.splice(ours, 1);
  const count = Math.max(0, Math.min(3, found - 1));
  const seated = Array.from({ length: count }, (_, index) => others[index] ?? { name: "Player", member: null });
  const seats: SearchSeat[] = [{ view: 0, name: selfNames[0] || "You", member: selfMember, self: true }];
  FOUND_VIEWS.forEach((view, index) => {
    seats.push({ view, name: seated[index]?.name ?? null, member: seated[index]?.member ?? null, self: false });
  });
  return seats;
}

// Whole seconds left, counted down from the server's last word: never below
// zero, and never above what it said.
export function secondsShown(secondsLeft: number, elapsedMs: number): number {
  return Math.max(0, Math.min(secondsLeft, Math.ceil(secondsLeft - elapsedMs / 1000)));
}

// Under an invite link's join button: how many seats are left.
export function seatsNote(seated: number): string {
  const free = Math.max(0, 4 - seated);
  return free === 1 ? "One seat left" : `${free} seats free`;
}

// Why an invite link's table can't be joined, and what to do instead.
export function unavailableNote(roomName: string, state: TableState): string {
  const table = `“${roomName}”`;
  switch (state) {
    case "full":
      return `${table} is full. Play online, or open a table of your own.`;
    case "playing":
      return `The match at ${table} has already started. Play online, or open a table of your own.`;
    case "finished":
      return `The match at ${table} has finished. Play online, or open a table of your own.`;
    case "closed":
      return `${table} was closed by its host. Play online, or open a table of your own.`;
    default:
      return `${table} isn't open any more. Play online, or open a table of your own.`;
  }
}
