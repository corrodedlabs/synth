import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { GameAction, GameModel, gameReducer, initialGameModel } from "./GameModel";
import { GameSession, SessionCallbacks } from "./GameSession";
import { memberDisplayName } from "../ui/PlayerProfile";
import { leftMatch, lobbyToReopen, playingInAnotherTab, rememberLeft, rememberLobby } from "./seatMemory";

// A server that answers what every connection needs. A test says the rest with frame().
class FakeSocket {
  static OPEN = 1;
  static all: FakeSocket[] = [];
  static network: "up" | "silent" = "up"; // silent: connections never open, pings are never answered
  static welcome = true;
  static names = true; // false: a server from before names
  static get last() {
    return FakeSocket.all[FakeSocket.all.length - 1];
  }
  onopen: (() => void) | null = null;
  onclose: (() => void) | null = null;
  onerror: (() => void) | null = null;
  onmessage: ((message: { data: string }) => void) | null = null;
  readyState = 0;
  sent: string[] = [];
  constructor() {
    FakeSocket.all.push(this);
    if (FakeSocket.network === "silent") return;
    setTimeout(() => {
      this.readyState = 1;
      this.onopen?.();
    }, 1);
  }
  send(frame: string) {
    this.sent.push(frame);
    if (FakeSocket.network === "silent") return;
    if (frame.startsWith("(connect-user") && FakeSocket.welcome) this.frame("user-connected");
    if (frame.startsWith("(leave-game")) this.frame("(leaving)");
    if (frame.startsWith("(set-name")) this.frame(FakeSocket.names ? frame.replace("(set-name", "(name-set") : "invalid-request");
    if (frame === "(ping)") this.frame("pong");
  }
  frame(data: string) {
    this.onmessage?.({ data });
  }
  close() {
    const wasOpen = this.readyState < 2;
    this.readyState = 3;
    if (wasOpen) this.onclose?.();
  }
  // what it was sent once it had said who it was
  get asked() {
    return this.sent.filter((frame) => !/^\((client-hello|connect-user|set-name|ping)/.test(frame));
  }
}

const ME = "asha-k3j2x1@game.local";
const PACING = { trickReadMs: 0, trickResolveMs: 0, bidPauseMs: 0, cardPauseMs: 0, dealCompleteMs: 0 };

let saved: Map<string, string>;
let model: GameModel;
let session: GameSession;
let actions: GameAction[];
let heard: { status: string[]; calls: Array<[string, ...unknown[]]> };

function newSession(name = "Asha", email?: string, extra: Partial<SessionCallbacks> = {}): GameSession {
  const note = (what: string) => (...args: unknown[]) => void heard.calls.push([what, ...args]);
  session = new GameSession(
    {
      dispatch: (action) => {
        actions.push(action);
        model = gameReducer(model, action);
        if (action._tag === "PhaseChanged" && action.phase === "idle") session.destroy();
      },
      getModel: () => model,
      getPacing: () => PACING as never,
      status: (text) => void heard.status.push(text),
      presentDeal: () => 0,
      emote: note("emote"),
      turnTimer: note("turnTimer"),
      dealTimer: note("dealTimer"),
      timedOut: note("timedOut"),
      dealtForUs: note("dealtForUs"),
      cardReturned: note("cardReturned"),
      seatAbandoned: note("seatAbandoned"),
      seatResolved: note("seatResolved"),
      standings: note("standings"),
      joinRefused: note("joinRefused"),
      replaced: note("replaced"),
      broken: note("broken"),
      ...extra,
    },
    name,
    email
  );
  return session;
}

const settle = (ms = 10) => vi.advanceTimersByTimeAsync(ms);
const said = (what: string) => heard.calls.filter(([name]) => name === what);
const say = async (...frames: string[]) => {
  for (const frame of frames) FakeSocket.last.frame(frame);
  await settle();
};

const MEMBERS = `("b@x" bot-1 "c@x" "${ME}")`;
const snapshot = (fields = "") =>
  `(game-snapshot ((room . "t") (members "b@x" bot-1 "c@x" "${ME}") (your-seat . 3) (hand-number . 1) (evens . 0) ` +
  `(odds . 0) (target . 6) (trick-leader . 3) (trump-exposed . #f) (points) (tricks) (trick) ` +
  `(your-hand #s(card jack 7 club 3) #s(card seven 0 heart 0)) ${fields}))`;
const PLAYING = "(stage . playing) (awaiting . 3) (turn-ends-in . 20) (request play-card (cards-played) (game-state (trump-suit . #f) (first-suit . #f)))";

// connected and in the middle of a match, asked to play
async function inMatch() {
  newSession().rejoin();
  session.start();
  await settle();
  await say(snapshot(PLAYING));
  expect(model.hand).toHaveLength(2);
}

beforeEach(() => {
  vi.useFakeTimers();
  FakeSocket.all = [];
  FakeSocket.network = "up";
  FakeSocket.welcome = true;
  FakeSocket.names = true;
  saved = new Map([["game28-player-id", "k3j2x1"], ["game28-table-tag", "q7z"]]);
  vi.stubGlobal("localStorage", {
    getItem: (key: string) => saved.get(key) ?? null,
    setItem: (key: string, value: string) => void saved.set(key, value),
    removeItem: (key: string) => void saved.delete(key),
  });
  vi.stubGlobal("window", { location: { search: "" } });
  vi.stubGlobal("WebSocket", FakeSocket);
  vi.stubGlobal("reportError", vi.fn());
  vi.spyOn(console, "debug").mockImplementation(() => {});
  vi.spyOn(console, "warn").mockImplementation(() => {});
  vi.spyOn(console, "error").mockImplementation(() => {});
  model = initialGameModel;
  actions = [];
  heard = { status: [], calls: [] };
});
afterEach(() => {
  session.destroy();
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe("asking for a seat before we are connected", () => {
  it("waits for the server to know us, then sends only the last request", async () => {
    FakeSocket.welcome = false;
    newSession().requestStandings("week");
    session.start();
    await settle(2_000);
    session.createRoom();
    session.findMatch();
    expect(model.phase).toBe("searching"); // the screen changes at the press
    expect(FakeSocket.last.asked).toEqual([]);
    await say("user-connected");
    expect(FakeSocket.last.asked).toEqual([`(get-standings "${ME}" week)`, `(find-match "${ME}")`]);
  });

  it("asks for nothing when the search was cancelled first", async () => {
    FakeSocket.welcome = false;
    newSession().findMatch();
    session.start();
    await settle();
    session.cancelSearch();
    await settle(2_000);
    expect(model.phase).toBe("idle");
    expect(FakeSocket.last.asked).toEqual([]);
    expect(FakeSocket.last.readyState).toBe(3);
  });

  it("closes a connection it gives up on before it opened", async () => {
    FakeSocket.network = "silent";
    newSession().findMatch();
    session.start();
    await settle();
    session.destroy();
    await settle();
    expect(FakeSocket.last.readyState).toBe(3);
  });
});

describe("a dead connection", () => {
  it("is given up on after 8 seconds, and tried again before saying so", async () => {
    FakeSocket.network = "silent";
    newSession().findMatch();
    session.start();
    await settle(8_100);
    expect(FakeSocket.all).toHaveLength(1);
    expect(FakeSocket.all[0].readyState).toBe(3);
    await settle(1_000);
    expect(FakeSocket.all).toHaveLength(2);
    await settle(20_000);
    expect(FakeSocket.all).toHaveLength(3);
    expect(model.phase).toBe("idle");
    expect(heard.status.at(-1)).toContain("Can't reach the game");
  });

  it("is tried once on the way back to a match, whose holding screen keeps at it", async () => {
    FakeSocket.network = "silent";
    newSession().rejoin();
    session.start();
    await settle(12_000);
    expect(FakeSocket.all).toHaveLength(1);
    expect(model.phase).toBe("idle");
  });

  it("is noticed within 4 seconds of coming back to the page", async () => {
    await inMatch();
    FakeSocket.network = "silent";
    session.nudge();
    await settle(3_900);
    expect(model.phase).toBe("playing");
    await settle(200);
    expect(model.phase).toBe("idle");
  });

  it("is noticed within 20 seconds when nothing says so", async () => {
    await inMatch();
    FakeSocket.network = "silent";
    await settle(20_100);
    expect(model.phase).toBe("idle");
  });

  it("is told apart from a live one", async () => {
    await inMatch();
    session.nudge();
    await settle(60_000);
    expect(model.phase).toBe("playing");
    expect(FakeSocket.all).toHaveLength(1);
  });
});

describe("a match given up while offline", () => {
  it("is left before anything else, and the next table waits for the old seat to be free", async () => {
    rememberLeft(ME, false);
    newSession().createRoom();
    session.start();
    await settle();
    expect(FakeSocket.all).toHaveLength(2);
    expect(FakeSocket.all[0].asked).toEqual([`(leave-game "${ME}")`]);
    expect(FakeSocket.all[0].readyState).toBe(3);
    await say("(error already-in-match)");
    expect(FakeSocket.last.asked).toHaveLength(1); // not (rejoin …), which would pull us back in
    await settle(1_100);
    expect(FakeSocket.last.asked.map((frame) => frame.slice(0, 10))).toEqual(["(make-room", "(make-room"]);
    await say("room-created");
    expect(model.phase).toBe("lobby");
    expect(leftMatch()).toBeNull();
  });

  it("is left under the name it was played under", async () => {
    rememberLeft("old-name-k3j2x1@game.local", false);
    newSession().findMatch();
    session.start();
    await settle();
    expect(FakeSocket.all[0].asked).toEqual(['(leave-game "old-name-k3j2x1@game.local")']);
    expect(FakeSocket.last.asked).toEqual([`(find-match "${ME}")`]);
  });

  it("still goes back to a match nobody left", async () => {
    newSession().createRoom();
    session.start();
    await settle();
    await say("(error already-in-match)");
    expect(FakeSocket.last.asked.at(-1)).toBe(`(rejoin "${ME}")`);
  });

  it("can't take us out of a later match", async () => {
    newSession().createRoom();
    session.start();
    await settle();
    rememberLeft(ME, false); // from another tab, never delivered
    await say("room-created");
    expect(leftMatch()).toBeNull();
    rememberLeft(ME, false);
    await settle(13 * 3600_000);
    expect(leftMatch()).toBeNull();
  });

  it("is remembered until the server has answered a leave", async () => {
    await inMatch();
    FakeSocket.network = "silent";
    session.leaveGame();
    expect(leftMatch()).toMatchObject({ email: ME, told: false });
    await settle(3_100);
    expect(FakeSocket.last.readyState).toBe(3);
    expect(leftMatch()).toMatchObject({ told: false });
    FakeSocket.network = "up";
    await inMatch(); // the next connection says it again
    expect(FakeSocket.all[1].asked).toEqual([`(leave-game "${ME}")`]);
  });
});

describe("an error while handling a message", () => {
  it("is reported without the message, and the session lets go", async () => {
    await inMatch();
    const problem = new Error("made to fail");
    session.destroy();
    newSession("Asha", undefined, { seatResolved: () => { throw problem; } }).rejoin();
    session.start();
    await settle();
    await say(snapshot(PLAYING), `(seat-replaced 1 bot-7 ${MEMBERS})`);
    expect(reportError).toHaveBeenCalledWith(problem);
    expect(vi.mocked(console.error).mock.calls.flat().join(" ")).not.toContain("@");
    expect(said("broken")).toHaveLength(1);
    expect(FakeSocket.last.readyState).toBe(3);
    expect(saved.get("game28-active-match")).toBe(ME); // so the page comes back to it
  });

  it("covers a frame that can't be read", async () => {
    await inMatch();
    await say("(played 0 #s(card joker 9 club 0))");
    expect(reportError).toHaveBeenCalledTimes(1);
    expect(said("broken")).toHaveLength(1);
  });
});

describe("a card the server refuses", () => {
  it("comes back from the server's state, with the reason", async () => {
    await inMatch();
    session.playCard(model.hand[0]);
    expect(model.hand).toHaveLength(1);
    await say("(error invalid-card)");
    expect(FakeSocket.last.asked.at(-1)).toBe(`(rejoin "${ME}")`);
    await say(snapshot(PLAYING));
    expect(model.hand).toHaveLength(2);
    expect(model.playedCards).toHaveLength(0);
    expect(model.pendingRequest?.kind).toBe("play");
    expect(said("cardReturned")[0][1]).toContain("follow suit");
  });

  it("asks for nothing when the card is accepted", async () => {
    await inMatch();
    session.playCard(model.hand[0]);
    await say("(played 3 #s(card jack 7 club 3))");
    expect(FakeSocket.last.asked.filter((frame) => frame.startsWith("(rejoin"))).toHaveLength(1); // inMatch's own
    expect(actions.filter(({ _tag }) => _tag === "SnapshotRestored")).toHaveLength(1);
  });

  it("is put right when the server had already picked another", async () => {
    await inMatch();
    session.playCard(model.hand[0]);
    await say("(played 3 #s(card seven 0 heart 0))");
    expect(FakeSocket.last.asked.at(-1)).toBe(`(rejoin "${ME}")`);
  });
});

describe("a friends' table", () => {
  const TABLE = "Asha's table #q7z";

  it("is remembered, and gone back to as the host", async () => {
    newSession().createRoom();
    session.start();
    await settle();
    await say("room-created", `(room-members "${TABLE}" ("${ME}") 2 ("${ME}" "" "" ""))`);
    expect(lobbyToReopen()).toMatchObject({ email: ME, room: TABLE });
    FakeSocket.last.close();
    await settle();
    expect(lobbyToReopen()).not.toBeNull();

    model = initialGameModel;
    newSession("Asha", ME).returnToTable(TABLE);
    session.start();
    await settle();
    expect(FakeSocket.last.asked).toEqual([`(join-room "${TABLE}" "${ME}")`]);
    await say(`(room-members "${TABLE}" ("b@x" "${ME}") 2 ("${ME}" "" "" "b@x") ("b@x"))`);
    expect(model).toMatchObject({ phase: "lobby", isHost: true, roomName: TABLE, lobbyAway: ["b@x"] });
    await say('(start-game-failed room-not-ready ("b@x"))', '(player-disconnected "b@x" 280)');
    expect(heard.status.at(-1)).toMatch(/is away\. Wait for them/);
    await say(`(room-members "${TABLE}" ("b@x" "${ME}") 2 ("${ME}" "" "" "b@x"))`);
    expect(model.lobbyAway).toEqual([]);
  });

  it("says so when it closed meanwhile, and isn't asked for again", async () => {
    rememberLobby({ email: ME, room: TABLE });
    newSession("Asha", ME).returnToTable(TABLE);
    session.start();
    await settle();
    await say("(error no-such-room)");
    expect(heard.status.at(-1)).toContain("closed while you were away");
    expect(lobbyToReopen()).toBeNull();

    model = initialGameModel;
    newSession("Asha", ME).returnToTable("Ravi's table #abc");
    session.start();
    await settle();
    await say("(error no-such-room)");
    expect(said("joinRefused")).toEqual([["joinRefused", "Ravi's table #abc"]]);
  });

  it("goes by the name the server gave it when ours was taken", async () => {
    newSession().createRoom();
    session.start();
    await settle();
    await say(`(table-name "${TABLE} (2)")`, "room-created");
    expect(model.roomName).toBe(`${TABLE} (2)`);
    expect(lobbyToReopen()?.room).toBe(`${TABLE} (2)`);
    session.addBot(1);
    expect(FakeSocket.last.asked.at(-1)).toContain(`"${TABLE} (2)"`);
  });

  it("is forgotten once the match starts, even before the deal has shown", async () => {
    newSession("Asha", undefined, { presentDeal: () => 7_000 }).createRoom();
    session.start();
    await settle();
    await say("room-created", `(room-members "${TABLE}" ("b@x" "c@x" "d@x" "${ME}") 2)`);
    expect(lobbyToReopen()).not.toBeNull();
    await say("(hand first (#s(card jack 7 club 3) #s(card seven 0 heart 0)))");
    await settle(6_000); // a heartbeat passes
    expect(saved.get("game28-active-match")).toBe(ME);
    expect(lobbyToReopen()).toBeNull();
  });

  it("isn't gone back to long after", () => {
    newSession();
    rememberLobby({ email: ME, room: TABLE }, Date.now() - 16 * 60_000);
    expect(lobbyToReopen()).toBeNull();
  });

  it("is news to nobody who hasn't asked to go back", async () => {
    newSession().requestStandings("week");
    session.start();
    await settle();
    await say(`(room-members "${TABLE}" ("b@x" "${ME}") 2)`);
    expect(model.phase).toBe("connecting");
  });
});

describe("another tab taking over", () => {
  it("stops everything here, at once", async () => {
    await inMatch();
    expect(playingInAnotherTab()).toBe(false);
    FakeSocket.last.frame("(session-replaced)");
    expect(said("replaced")).toEqual([["replaced", "match"]]);
    session.destroy(); // as GameState does on hearing it
    const { sent } = FakeSocket.last;
    const before = sent.length;
    await settle(120_000);
    expect(sent).toHaveLength(before);
    expect(FakeSocket.all).toHaveLength(1);
    saved.set("game28-playing-tab", "the other one");
    expect(playingInAnotherTab()).toBe(true);
  });
});

describe("names", () => {
  const PLAYER = "player-k3j2x1@game.local";

  it("go before the player does, in any script, and the table is called after them", async () => {
    newSession("മീര").createRoom();
    session.start();
    await settle();
    expect(FakeSocket.last.sent.slice(1, 3)).toEqual(['(set-name "മീര")', expect.stringContaining(`"${PLAYER}"`)]);
    expect(FakeSocket.last.asked[0]).toContain('"മീര\'s table #q7z"');
  });

  it("are the ones the server settled on", async () => {
    newSession("  Asha   Rao ").createRoom();
    session.start();
    vi.spyOn(FakeSocket.prototype, "send").mockImplementation(function (this: FakeSocket, frame: string) {
      this.sent.push(frame);
      if (frame.startsWith("(set-name")) this.frame('(name-set "Asha Rao")');
      if (frame.startsWith("(connect-user")) this.frame("user-connected");
    });
    await settle();
    expect(session.displayName).toBe("Asha Rao");
    expect(FakeSocket.last.asked[0]).toContain('"Asha Rao\'s table #q7z"');
  });

  it("show as Player when the server can't show them", async () => {
    newSession("Server");
    session.start();
    await settle();
    FakeSocket.last.frame('(name-set "")');
    expect(session.displayName).toBe("Player");
    expect(session.roomName).toBe("Player's table #q7z");
  });

  it("are shown for the emails that come after them, and drawn again when they change", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say('(player-names (("b@x" "अनिल कुमार") ("c@x" "")))', snapshot(PLAYING));
    expect(model.seatNames).toEqual(["Asha", "अनिल कुमार", expect.any(String), "Player"]);
    await say('(player-names (("b@x" "José 👨‍👩‍👧")))');
    expect(model.seatNames?.[1]).toBe("José 👨‍👩‍👧");
    await say('(seat-replaced 0 "b@x" ' + MEMBERS + ")");
    expect(heard.status.at(-1)).toBe("José 👨‍👩‍👧 is back.");
  });

  it("are forgotten with the connection that told them", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say('(player-names (("b@x" "José")))', snapshot(PLAYING));
    session.destroy();
    model = initialGameModel;
    await inMatch();
    expect(model.seatNames?.[1]).toBe("b");
  });

  it("are ours as we typed them at a table of our own, before the server has told us any", async () => {
    for (const name of ["Asha Rao", "محمد علي", "മീര"]) {
      newSession(name).createRoom();
      session.start();
      await settle();
      await say("room-created");
      expect(model.members).toEqual([session.email]);
      expect(memberDisplayName(session.email, model.members)).toBe(name);
      actions = [];
      session.rename(`${name} 2`);
      await settle();
      expect(memberDisplayName(session.email, model.members)).toBe(`${name} 2`);
      expect(actions.map((action) => action._tag)).toEqual(["NamesChanged"]); // and it is drawn again
      session.destroy();
      model = initialGameModel;
    }
  });

  it("change on the same connection, also in a match, and never the email", async () => {
    await inMatch();
    session.rename("മീര");
    expect(FakeSocket.all).toHaveLength(1);
    expect(FakeSocket.last.sent.at(-1)).toBe('(set-name "മീര")');
    expect(FakeSocket.last.sent.filter((frame) => frame.startsWith("(connect-user"))).toHaveLength(1);
    expect(saved.get("game28-player-name")).toBe("മീര");
    expect(saved.get("game28-active-match")).toBe(ME);
    session.playCard(model.hand[0]);
    expect(FakeSocket.last.asked.at(-1)).toContain(`"${ME}"`);
  });

  it("are settled before the table that is called after them is made", async () => {
    newSession().requestStandings("week");
    session.start();
    await settle();
    const answer = vi.spyOn(FakeSocket.last, "frame").mockImplementation(() => {});
    session.rename("Meera");
    session.createRoom();
    expect(FakeSocket.last.asked).toHaveLength(1); // the standings
    answer.mockRestore();
    await say('(name-set "Meera")');
    expect(FakeSocket.last.asked.at(-1)).toContain('"Meera\'s table #q7z"');
  });

  it("don't hold anything up on a server from before them", async () => {
    FakeSocket.names = false;
    newSession().requestStandings("week");
    session.start();
    await settle();
    session.rename("Meera");
    session.createRoom();
    await settle();
    expect(FakeSocket.last.asked.at(-1)).toContain('"Meera\'s table #q7z"');
  });

  it("name the next table, when they changed during a match", async () => {
    await inMatch();
    session.rename("Meera");
    await say('(game-aborted "T")');
    session.createRoom();
    expect(FakeSocket.last.asked.at(-1)).toContain('"Meera\'s table #q7z"');
  });

  it("keep the id, whatever name is stored", async () => {
    for (const name of ["Asha", "മീര", "", "José", "🔥"]) {
      expect(newSession(name).email).toMatch(/-k3j2x1@game\.local$/);
    }
    expect(newSession("മീര", ME).email).toBe(ME);
    expect(saved.get("game28-player-id")).toBe("k3j2x1");
  });
});

describe("the vote on a lost seat", () => {
  it("is asked again after a reload, and closed when the player is back", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say(snapshot('(stage . playing) (vote (seat . 0) (email . "b@x"))'));
    expect(said("seatAbandoned")).toHaveLength(1);
    await say(`(seat-replaced 0 "b@x" ${MEMBERS})`);
    expect(said("seatResolved")).toHaveLength(1);
    expect(heard.status.at(-1)).toMatch(/is back\.$/);
  });

  it("says a bot took our seat", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say("(no-running-game replaced)");
    expect(heard.status.at(-1)).toContain("a bot took your seat");
    expect(model.phase).toBe("idle");
  });
});

describe("a match the server can't bring up yet", () => {
  it("is kept, to be asked for again", async () => {
    newSession("Asha", ME).rejoin();
    session.start();
    await settle();
    saved.set("game28-active-match", ME);
    FakeSocket.last.frame("(error match-not-ready)");
    FakeSocket.last.close();
    await settle();
    expect(model.phase).toBe("idle");
    expect(saved.get("game28-active-match")).toBe(ME);
  });
});

describe("time limits and hands won", () => {
  it("tells a turn's clock from the next deal's", async () => {
    await inMatch();
    await say("(turn-timer 3 20)");
    expect(said("turnTimer").at(-1)?.[1]).toBe(0);
    const result = "(hand . 1) (bidder . 3) (bid . 16) (made . #t) (delta . 1) (evens . 0) (odds . 1) (target . 6)";
    await say(`(hand-result (${result} (hands-won (evens . 0) (odds . 1))))`, "(turn-timer 3 60)");
    expect(said("dealTimer")).toEqual([["dealTimer", expect.any(Number)]]);
    expect(model.handsWon).toBe(1); // we sit at 3
  });

  it("goes by the snapshot between hands", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say(snapshot("(stage . between-hands) (next-hand-in . 41) (hands-won (evens . 2) (odds . 5))"));
    expect(said("dealTimer")).toHaveLength(1);
    expect(said("turnTimer")).toHaveLength(0);
    expect(model.handsWon).toBe(5);
  });

  it("knows no hands won when the server doesn't", async () => {
    await inMatch();
    await say("(match-over ((winner . odds) (evens . 0) (odds . 6) (hands . 6) (hands-won . #f)))");
    expect(model).toMatchObject({ phase: "finished", handsWon: null });
  });

  it("shows the trump the server chose for us", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say(snapshot("(stage . choosing-trump) (awaiting . 3) (turn-ends-in . 5) (request choose-trump)"));
    await say("(timed-out 3)", "(trump-selected club)");
    expect(model).toMatchObject({ pendingRequest: null, trumpSuit: "clubs" });
    expect(said("timedOut")).toEqual([["timedOut", 0]]);
  });
});

describe("the start screen's own connection", () => {
  it("says nothing about connecting, and tells the server who is looking", async () => {
    const players: unknown[] = [];
    const s = newSession("Asha", ME, { players: (event) => void players.push(event), connected: () => s.watchPlayers(true) });
    s.start();
    await settle();
    expect(heard.status).toEqual([]);
    expect(actions.filter((action) => action._tag === "PhaseChanged")).toEqual([]);
    expect(FakeSocket.last.asked).toEqual(["(watch-players #t)"]);
    FakeSocket.last.frame("(players-online 2)");
    await settle();
    expect(players).toEqual([{ _tag: "PlayersOnline", count: 2 }]);
  });

  it("asks nothing about players before the server knows us", () => {
    const s = newSession("Asha", ME);
    s.start();
    expect(s.sendAboutPlayers({ _tag: "GetPlayers" })).toBe(false);
  });
});

describe("the end of the auction", () => {
  it("lights nobody, once the bid is won", async () => {
    newSession().rejoin();
    session.start();
    await settle();
    await say(snapshot("(stage . bidding)"), "(turn 0)");
    expect(model.activePlayer).toBe(1);
    await say("(bid-placed 0 pass)", "(bid-result (17 . 1))");
    expect(model).toMatchObject({ finalBid: 17, activePlayer: null });
  });
});
