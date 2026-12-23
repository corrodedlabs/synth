import { describe, expect, it } from "vitest";
import {
  bidderDelta,
  bidOwnerLabel,
  bustReasonNote,
  countHumanMembers,
  handProgress,
  handResultCopy,
  isMatchDecided,
  lineFraction,
  lobbySeats,
  matchGoalNote,
  matchPointsEarned,
  matchStandingsCard,
  matchWinBonus,
  pipRow,
  progressLabel,
  scoreText,
  searchSeats,
  seatsNote,
  secondsShown,
  signedText,
  unavailableNote,
} from "./HudModel";

describe("pipRow", () => {
  it("draws one pip per point to the target", () => {
    expect(pipRow(2, 6)).toEqual({ total: 6, filled: 2, number: "2" });
    expect(pipRow(1, 2)).toEqual({ total: 2, filled: 1, number: "1" });
    expect(pipRow(6, 6)).toEqual({ total: 6, filled: 6, number: "6" });
  });

  it("shows the number too when a score is negative", () => {
    expect(pipRow(-2, 6)).toEqual({ total: 6, filled: 0, number: "−2" });
    expect(pipRow(-4, 2)).toEqual({ total: 2, filled: 0, number: "−4" });
  });

  it("copes with a score past the target and with odd targets", () => {
    expect(pipRow(8, 6)).toEqual({ total: 6, filled: 6, number: "8" });
    expect(pipRow(0, 0).total).toBe(1);
    const long = pipRow(10, 40);
    expect(long.total).toBe(12);
    expect(long.filled).toBe(3);
    expect(long.number).toBe("10");
  });
});

describe("result wording", () => {
  it("signs points with a real minus", () => {
    expect(signedText(1)).toBe("+1");
    expect(signedText(-2)).toBe("−2");
    expect(scoreText(-2)).toBe("−2");
    expect(scoreText(3)).toBe("3");
  });

  it("turns our-side swings back into the bidders' change", () => {
    expect(bidderDelta(1, true)).toBe(1);
    expect(bidderDelta(-2, true)).toBe(-2);
    // their bid made: their score rose, the swing from our side is −1
    expect(bidderDelta(-1, false)).toBe(1);
    // their bid set: their score fell by 2, the swing from our side is +2
    expect(bidderDelta(2, false)).toBe(-2);
    expect(bidderDelta(0, false)).toBeNull();
  });

  it("says who the points go to", () => {
    const base = { bidderName: "You", bid: 18, took: 19, made: true };
    expect(handResultCopy({ ...base, delta: 1, bidderIsOurs: true })).toEqual({
      seal: "MADE",
      detail: "You bid 18 and took 19",
      points: "+1",
    });
    expect(
      handResultCopy({ ...base, took: 15, made: false, delta: -2, bidderIsOurs: true }).points
    ).toBe("−2");
    expect(
      handResultCopy({ ...base, bidderName: "Mira", delta: 1, bidderIsOurs: false })
    ).toEqual({ seal: "MADE", detail: "Mira bid 18 and took 19", points: "+1 to them" });
    expect(
      handResultCopy({ ...base, bidderName: "Mira", made: false, delta: -2, bidderIsOurs: false })
        .points
    ).toBe("−2 to them");
    expect(handResultCopy({ ...base, delta: null, bidderIsOurs: true }).points).toBeNull();
  });
});

describe("hand progress", () => {
  it("keeps the line on the table's 28 points", () => {
    expect(lineFraction(0)).toBe(0);
    expect(lineFraction(14)).toBe(0.5);
    expect(lineFraction(40)).toBe(1);
    expect(lineFraction(-3)).toBe(0);
  });

  it("tracks both teams' progress toward their respective targets", () => {
    expect(progressLabel(9, 3, null, false)).toBe("");
    expect(handProgress(9, 3, null, false)).toBeNull();
    expect(progressLabel(9, 3, 18, true)).toBe("You 9/18 · Them 3/11");
    expect(progressLabel(9, 7, 18, false)).toBe("You 9/11 · Them 7/18");

    const ours = handProgress(18, 4, 18, true);
    expect(ours).toEqual({
      ourGoal: 18,
      theirGoal: 11,
      ourClinched: true,
      theirClinched: false,
      notchFraction: 18 / 28,
    });

    const theirs = handProgress(11, 7, 18, false);
    expect(theirs).toEqual({
      ourGoal: 11,
      theirGoal: 18,
      ourClinched: true,
      theirClinched: false,
      notchFraction: 10 / 28,
    });
  });

  it("names the owner of the bid", () => {
    expect(bidOwnerLabel(null, null)).toBe("");
    expect(bidOwnerLabel(0, "You")).toBe("your bid");
    expect(bidOwnerLabel(1, "Mira")).toBe("Mira's bid");
    expect(bidOwnerLabel(1, null)).toBe("their bid");
  });
});

describe("lobbySeats", () => {
  it("uses the server's seats when it has sent them, from our side of the table", () => {
    const seats = lobbySeats(["bot", "host"], "host", ["host", null, null, "bot"]);
    expect(seats.map((seat) => seat.member)).toEqual(["host", null, null, "bot"]);
    expect(seats.map((seat) => seat.seat)).toEqual([0, 1, 2, 3]);
    const guest = lobbySeats(["bot", "host"], "bot", ["host", null, null, "bot"]);
    expect(guest.map((seat) => seat.member)).toEqual(["bot", "host", null, null]);
    expect(guest[2].seat).toBe(1);
  });

  const occupied = (members: readonly string[], self: string) =>
    Object.fromEntries(
      lobbySeats(members, self)
        .filter((seat) => seat.member !== null)
        .map((seat) => [seat.view, seat.member])
    );

  it("seats a host alone at the bottom, the first arrival to their left", () => {
    const seats = lobbySeats(["host"], "host");
    expect(seats[0].member).toBe("host");
    expect(seats.find((seat) => seat.next)?.view).toBe(3);
  });

  it("matches the final seating at every stage", () => {
    // the final server order, as the deal will translate it for the host:
    // view = (position - myPosition) mod 4
    const final = ["c", "b", "a", "host"];
    expect(occupied(final, "host")).toEqual({ 0: "host", 1: "c", 2: "b", 3: "a" });
    expect(occupied(["a", "host"], "host")).toEqual({ 0: "host", 3: "a" });
    expect(occupied(["b", "a", "host"], "host")).toEqual({ 0: "host", 2: "b", 3: "a" });
  });

  it("gives a guest the same table from their own side", () => {
    expect(occupied(["c", "b", "a", "host"], "a")).toEqual({ 0: "a", 1: "host", 2: "c", 3: "b" });
    // already seated members keep those places before c arrives
    expect(occupied(["b", "a", "host"], "a")).toEqual({ 0: "a", 1: "host", 3: "b" });
  });

  it("points at the seat the next arrival takes", () => {
    const next = (members: readonly string[], self: string) =>
      lobbySeats(members, self).find((seat) => seat.next)?.view;
    expect(next(["a", "host"], "host")).toBe(2);
    expect(next(["b", "a", "host"], "host")).toBe(1);
    expect(next(["c", "b", "a", "host"], "host")).toBeUndefined();
    // for guest a, b sits at view 3: the next arrival (c) takes view 2
    expect(next(["b", "a", "host"], "a")).toBe(2);
  });
});

describe("searchSeats", () => {
  it("seats us alone at the bottom with three empty seats", () => {
    expect(searchSeats(1, [], ["Asha"])).toEqual([
      { view: 0, name: "Asha", member: null, self: true },
      { view: 2, name: null, member: null, self: false },
      { view: 1, name: null, member: null, self: false },
      { view: 3, name: null, member: null, self: false },
    ]);
  });

  it("puts the first person found across the table, leaving our own name out", () => {
    const seats = searchSeats(2, ["asha", "Birju"], ["Asha", "asha"]);
    expect(seats.map((seat) => seat.name)).toEqual(["Asha", "Birju", null, null]);
  });

  it("carries each found player's member id, and finds us by ours", () => {
    const seats = searchSeats(
      2,
      ["Asha", "Birju"],
      ["Someone else"],
      ["asha-aaaaaa@game.local", "birju-bbbbbb@game.local"],
      "asha-aaaaaa@game.local"
    );
    expect(seats[0]).toMatchObject({ view: 0, self: true, member: "asha-aaaaaa@game.local" });
    expect(seats.find((seat) => seat.view === 2)).toMatchObject({ name: "Birju", member: "birju-bbbbbb@game.local" });
  });

  it("leaves member ids empty when an older server sends names only", () => {
    const seats = searchSeats(2, ["Asha", "Birju"], ["Asha"]);
    expect(seats.find((seat) => seat.view === 2)).toMatchObject({ name: "Birju", member: null });
  });

  it("takes the names as they are when ours isn't among them", () => {
    const seats = searchSeats(3, ["Birju", "Chitra"], ["Asha"]);
    expect(seats.map((seat) => seat.name)).toEqual(["Asha", "Birju", "Chitra", null]);
  });

  it("keeps someone who shares our name", () => {
    const seats = searchSeats(3, ["Asha", "Asha", "Birju"], ["Asha"]);
    expect(seats.map((seat) => seat.name)).toEqual(["Asha", "Asha", "Birju", null]);
  });

  it("still shows a seat for someone found without a name", () => {
    const seats = searchSeats(2, [], ["Asha"]);
    expect(seats.map((seat) => seat.name)).toEqual(["Asha", "Player", null, null]);
  });

  it("never seats more than four", () => {
    expect(searchSeats(6, ["A", "B", "C", "D", "E"], ["Z"]).filter((seat) => seat.name)).toHaveLength(4);
  });
});

describe("secondsShown", () => {
  it("counts down from the server's figure between messages", () => {
    expect(secondsShown(10, 0)).toBe(10);
    expect(secondsShown(10, 400)).toBe(10);
    expect(secondsShown(10, 1000)).toBe(9);
    expect(secondsShown(10, 9_500)).toBe(1);
  });

  it("stops at zero", () => {
    expect(secondsShown(3, 10_000)).toBe(0);
    expect(secondsShown(0, 0)).toBe(0);
  });
});

describe("invite link notes", () => {
  it("says how many seats are left", () => {
    expect(seatsNote(1)).toBe("3 seats free");
    expect(seatsNote(3)).toBe("One seat left");
  });

  it("says why a table can't be joined, as the app does", () => {
    expect(unavailableNote("T", "full")).toBe("“T” is full. Play online, or open a table of your own.");
    expect(unavailableNote("T", "finished")).toBe("The match at “T” has finished. Play online, or open a table of your own.");
    expect(unavailableNote("T", "gone")).toBe("“T” isn't open any more. Play online, or open a table of your own.");
  });
});

describe("bust rule & match payoff helpers", () => {
  it("recognises both +target win and -target bust", () => {
    expect(isMatchDecided(1, -1, 2)).toBe(false);
    expect(isMatchDecided(2, 0, 2)).toBe(true);
    expect(isMatchDecided(0, -2, 2)).toBe(true);
    expect(isMatchDecided(-2, 0, 2)).toBe(true);
    expect(isMatchDecided(-1, 0, 0)).toBe(true);
  });

  it("formats bust reasons and urgency notes", () => {
    expect(bustReasonNote(0, -2, 2)).toBe("They busted at −2 — you win!");
    expect(bustReasonNote(-2, 1, 2)).toBe("Busted at −2");
    expect(bustReasonNote(2, 0, 2)).toBe("");
    expect(matchGoalNote(1, 0, 2, 10)).toEqual({ text: "1 to win (+10 pts)", urgent: true });
    expect(matchGoalNote(0, -1, 2, 10)).toEqual({ text: "Set them to win (+10 pts)", urgent: true });
    expect(matchGoalNote(-1, 0, 2)).toEqual({ text: "On the brink (−2 busts)", urgent: true });
  });

  it("computes standings points earned", () => {
    expect(countHumanMembers(["asha-1@game.local", "bot-1", "bot-2", "bot-3"])).toBe(1);
    expect(matchWinBonus(2, 1)).toBe(10);
    expect(matchWinBonus(6, 2)).toBe(20);
    expect(matchPointsEarned(true, 2, 2, 1)).toBe(14);
    expect(matchPointsEarned(false, 1, 2, 1)).toBe(2);
  });

  it("builds visual match-over standings card data", () => {
    const rows = [
      { rank: 1, name: "Arjun", points: 48, played: 4, won: 3, handsWon: 8, isYou: false },
      { rank: 2, name: "Asha", points: 42, played: 3, won: 2, handsWon: 6, isYou: true },
      { rank: 3, name: "Kavi", points: 31, played: 3, won: 1, handsWon: 5, isYou: false },
      { rank: 4, name: "Nila", points: 18, played: 2, won: 1, handsWon: 2, isYou: false },
    ];
    const ranked = matchStandingsCard(
      {
        window: "week",
        you: { rank: 2, name: "Asha", named: true, points: 42, played: 3, won: 2, handsPlayed: 9, handsWon: 6 },
        rows,
      },
      12
    );
    expect(ranked.rank).toBe(2);
    expect(ranked.goalLabel).toBe("6 pts to #1 Arjun");
    expect(ranked.neighbors.map((r) => r.name)).toEqual(["Arjun", "Asha", "Kavi"]);
    expect(ranked.progress).toBeCloseTo(42 / 48, 3);

    const leader = matchStandingsCard(
      {
        window: "week",
        you: { rank: 1, name: "Arjun", named: true, points: 48, played: 4, won: 3, handsPlayed: 11, handsWon: 8 },
        rows: rows.map((r) => ({ ...r, isYou: r.rank === 1 })),
      },
      14
    );
    expect(leader.rank).toBe(1);
    expect(leader.progress).toBe(1);
    expect(leader.goalLabel).toBe("Leading this week ✦");

    const unnamed = matchStandingsCard(
      {
        window: "week",
        you: { rank: 0, name: "Player", named: false, points: 35, played: 2, won: 2, handsPlayed: 6, handsWon: 5 },
        rows: rows.map((r) => ({ ...r, isYou: false })),
      },
      12
    );
    expect(unnamed.named).toBe(false);
    expect(unnamed.rank).toBe(0);
    expect(unnamed.goalLabel).toBe("Save a name to claim #3");
    expect(unnamed.neighbors.length).toBe(2);

    const pointless = matchStandingsCard(
      {
        window: "week",
        you: { rank: 0, name: "മീര", named: true, points: 0, played: 1, won: 0, handsPlayed: 1, handsWon: 0 },
        rows: rows.map((r) => ({ ...r, isYou: false })),
      },
      0
    );
    expect(pointless.goalLabel).toMatch(/^Win a hand to claim #\d+$/);
  });
});
