// Who is here, and inviting them: the players screen, which is the player's own table with the others under it,
// and the cards an invite arrives on. The server decides who is shown, who can be asked, and when an invite is
// over; this only draws what it says. The table itself is the ordinary friends' table (GameSession, updateLobby).

import type { GameModel } from "../game/GameModel";
import type { PlayerCommand, PlayerEntry, PlayerEvent, WaitingInvite } from "../net/protocol";
import { lobbySeats } from "./HudModel";
import { inSentence, monogram } from "./nameText";
import { playerProfile } from "./PlayerProfile";

export interface PlayersHost {
  // over the connection we have; false when there is none yet
  readonly send: (command: PlayerCommand) => boolean;
  readonly requireName: () => boolean;
  // connects, if we aren't
  readonly connect: () => void;
  readonly openTable: () => void;
  readonly leaveTable: () => void;
  readonly joinTable: (roomName: string) => void;
  readonly startWithBots: () => void;
  readonly shareTable: (roomName: string) => void;
  // the name our next table will have
  readonly nextTable: () => string;
  readonly chime: () => void;
  readonly say: (text: string) => void;
}

const TOLD_KEY = "game28-players-told";
const REFRESH_MS = 15_000;
// the seats in the order the server fills them, from ours: left, across, right
const GUEST_VIEWS = [3, 2, 1] as const;
const SUITS = ["♠", "♥", "♣", "♦"];
const TURNS = [0, 40, -30, 70, 10, -50];

const element = (id: string) => document.getElementById(id) as HTMLElement;

export function agoWords(seconds: number): string {
  const minutes = Math.floor(seconds / 60);
  if (minutes < 1) return "just now";
  if (minutes < 60) return `${minutes} min ago`;
  const hours = Math.floor(minutes / 60);
  if (hours < 24) return hours === 1 ? "1 hour ago" : `${hours} hours ago`;
  const days = Math.floor(hours / 24);
  return days === 1 ? "yesterday" : `${days} days ago`;
}

const BUSY: Partial<Record<PlayerEntry["status"], string>> = {
  "in-match": "In a match",
  searching: "Finding a match",
  "at-table": "At a table",
};

// what became of an invite, in words; null when there is nothing to add to what shows
export function resultWords(result: string, name: string): string | null {
  const who = inSentence(name);
  switch (result) {
    case "sent":
    case "accepted":
    case "left":
      return null;
    case "declined":
      return `${who} can't play just now.`;
    case "no-answer":
      return `No answer from ${who}.`;
    case "away":
      return `${who} has just left. You can leave them an invite.`;
    case "busy":
      return `${who} is busy at another table.`;
    case "wait":
      return `You asked ${who} a moment ago. Give them some time.`;
    case "already":
      return `Your invite is already waiting for ${who}.`;
    case "too-many":
      return "That's a lot of invites. Try again later.";
    case "full":
      return "Your table is full.";
    case "no-name":
      return "Choose another name first, so they know who is asking.";
    case "hidden":
      return "Show yourself to other players first, so they can see who is asking.";
    case "gone":
      return "They can't be invited any more.";
    default:
      return null;
  }
}

function accentOf(id: string): string {
  let hash = 0;
  for (const character of id) hash = (hash * 31 + character.charCodeAt(0)) >>> 0;
  return ["var(--red)", "var(--indigo)", "var(--green)", "var(--ink)"][hash % 4];
}

function tag(name: string, className: string, text = ""): HTMLElement {
  const made = document.createElement(name);
  made.className = className;
  if (text) made.textContent = text;
  return made;
}

function button(className: string, text: string, press: () => void): HTMLButtonElement {
  const made = tag("button", className, text) as HTMLButtonElement;
  made.type = "button";
  made.addEventListener("click", press);
  return made;
}

// A brush ring with their initial in it.
function ring(id: string, name: string, state: "on" | "off" = "on"): HTMLElement {
  const made = tag("span", `pl-ring ${state}`, name ? monogram(name) : "");
  made.setAttribute("aria-hidden", "true");
  made.style.setProperty("--who", accentOf(id));
  made.style.setProperty("--rot", `${TURNS[(id.charCodeAt(1) || 0) % TURNS.length]}deg`);
  return made;
}

// The ring runs down until this moment (Date.now()).
function runDown(on: HTMLElement, from: number, until: number) {
  on.classList.add("ask");
  on.style.animationDuration = `${until - from}ms`;
  on.style.animationDelay = `${Math.min(0, from - Date.now())}ms`;
}

interface Asked {
  readonly id: string;
  readonly name: string;
  readonly from: number;
  readonly until: number;
}

type Card =
  | { readonly kind: "live"; readonly invite: Extract<PlayerEvent, { _tag: "Invited" }>; readonly from: number }
  | { readonly kind: "left"; readonly invites: readonly WaitingInvite[] };

export class PlayersScreen {
  private panel = element("players-panel");
  private homeButton = element("players-button");
  private note = element("players-note");
  private cardLayer = element("invite-card");
  private players: readonly PlayerEntry[] = [];
  private you: { readonly id: string; readonly name: string | null; readonly listed: boolean } | null = null;
  private loaded = false;
  private asked: Asked[] = [];
  // who said yes: they show at our table, not among the others, for as long as they are at one
  private joined = new Set<string>();
  // to invite as soon as our table is open
  private next: PlayerEntry[] = [];
  private model: GameModel | null = null;
  private self = "";
  private card: Card | null = null;
  private live: Extract<Card, { kind: "live" }>[] = [];
  private left: readonly WaitingInvite[] = [];
  private online: number | null = null;
  private refreshing: number | null = null;
  // someone we were asked to invite back, before we knew whether they are here
  private back: WaitingInvite | null = null;
  private drawn = "";

  constructor(private host: PlayersHost) {
    this.homeButton.addEventListener("click", () => this.open());
    element("lobby-players").addEventListener("click", () => this.open());
    element("players-back").addEventListener("click", () => this.goBack());
    element("players-start").addEventListener("click", () => host.startWithBots());
    element("players-share").addEventListener("click", () => {
      // The browser opens a window only straight from the tap, so the table opens behind it.
      host.shareTable(this.model?.roomName ?? host.nextTable());
      if (!this.atTable()) host.openTable();
    });
    element("players-listed").addEventListener("click", () => this.list(!(this.you?.listed ?? true)));
    element("players-note-hide").addEventListener("click", () => {
      this.list(false);
      this.told();
      host.say("Other players can't see you now.");
    });
    element("players-note-ok").addEventListener("click", () => this.told());
    element("invite-main").addEventListener("click", () => this.answer(true));
    element("invite-other").addEventListener("click", () => this.answer(false));
    element("invite-block").addEventListener("click", () => this.block());
    this.drawHome();
  }

  isOpen(): boolean {
    return !this.panel.classList.contains("hidden");
  }

  // Escape, or the phone's own way back.
  goBack() {
    if (!this.isOpen()) return;
    const alone = this.atTable() && this.model?.members.length === 1 && this.asked.length === 0;
    this.close();
    if (alone) this.host.leaveTable();
  }

  declineCard(): boolean {
    if (!this.card) return false;
    this.answer(false);
    return true;
  }

  open() {
    if (!this.host.requireName()) return;
    this.told();
    this.status("");
    this.panel.classList.remove("hidden");
    this.host.connect();
    this.refresh();
    this.refreshing ??= window.setInterval(() => this.refresh(), REFRESH_MS);
    this.draw();
  }

  close() {
    this.panel.classList.add("hidden");
    this.next = [];
    if (this.refreshing !== null) window.clearInterval(this.refreshing);
    this.refreshing = null;
  }

  // We are connected (again): what was asked before that is lost.
  connected() {
    this.asked = [];
    this.live = [];
    if (this.card?.kind === "live") this.showCard(null);
    if (this.isOpen()) this.refresh();
    if (!this.wasTold()) this.note.classList.remove("hidden");
  }

  // no connection: nothing we know is still true
  offline() {
    this.online = null;
    this.asked = [];
    this.live = [];
    if (this.card?.kind === "live") this.showCard(null);
    this.drawHome();
    this.draw();
  }

  // The table we are at has changed, or we have left it (a model with no lobby). playing: a match has us now.
  tableChanged(model: GameModel, self: string, playing: boolean) {
    const before = new Set(this.model?.members ?? []);
    const wasAtTable = this.atTable();
    this.model = model;
    this.self = self;
    if (playing) {
      this.close();
      this.asked = [];
      return;
    }
    if (this.atTable()) {
      const newcomer = wasAtTable && model.members.find((member) => !before.has(member));
      if (newcomer && this.isOpen()) this.host.chime();
      const waiting = this.next;
      this.next = [];
      for (const player of waiting) this.invite(player);
    } else {
      this.asked = [];
      this.joined.clear();
      if (wasAtTable && this.isOpen()) this.close();
    }
    this.draw();
    this.showNext();
  }

  handle(event: PlayerEvent) {
    switch (event._tag) {
      case "PlayersOnline":
        this.online = event.count;
        this.drawHome();
        if (this.isOpen()) this.refresh();
        break;
      case "Players":
        this.players = event.players;
        this.you = event.you;
        this.loaded = true;
        this.inviteBack();
        this.draw();
        break;
      case "Listed":
        if (this.you) this.you = { ...this.you, listed: event.listed };
        this.draw();
        break;
      case "InviteResult": {
        if (event.result !== "sent") this.asked = this.asked.filter((asked) => asked.id !== event.to);
        const player = this.players.find((entry) => entry.id === event.to);
        if (event.result === "left" || event.result === "already") {
          this.players = this.players.map((entry) => (entry.id === event.to ? { ...entry, invited: true } : entry));
          if (event.result === "left") this.host.say(`Invite left for ${inSentence(player?.name ?? "them")}.`);
        }
        this.tell(resultWords(event.result, player?.name ?? "They"));
        this.refresh();
        this.draw();
        break;
      }
      case "InviteAnswer": {
        const asked = this.asked.find((entry) => entry.id === event.id);
        this.asked = this.asked.filter((entry) => entry.id !== event.id);
        if (event.answer === "accepted") this.joined.add(event.id);
        if (asked) this.tell(resultWords(event.answer, asked.name));
        this.refresh();
        this.draw();
        break;
      }
      case "Invited":
        this.live.push({ kind: "live", invite: event, from: Date.now() });
        this.showNext();
        break;
      case "InviteOver":
        this.live = this.live.filter((card) => card.invite.invite !== event.invite);
        if (this.card?.kind === "live" && this.card.invite.invite === event.invite) {
          this.showCard(null);
          this.showNext();
        }
        break;
      case "LeftInvites":
        this.left = event.invites;
        this.showNext();
        break;
      case "PlayerBlocked":
        this.players = this.players.filter((entry) => entry.id !== event.id);
        this.draw();
        break;
    }
  }

  // --- what the player does ---

  private atTable(): boolean {
    return this.model !== null && this.model.phase === "lobby" && !this.model.online && this.model.roomName !== null;
  }

  private refresh() {
    if (this.isOpen() || this.back) this.host.send({ _tag: "GetPlayers" });
  }

  private invite(player: PlayerEntry) {
    if (this.asked.some((asked) => asked.id === player.id)) return;
    this.status("");
    if (!this.atTable()) {
      if (!this.next.some((entry) => entry.id === player.id)) this.next.push(player);
      if (this.next.length === 1) this.host.openTable();
      return;
    }
    if (this.asked.length + (this.model?.members.length ?? 0) >= 4) {
      return this.tell("Every seat is taken or asked for.");
    }
    if (!this.host.send({ _tag: "InvitePlayer", to: player.id })) return this.tell("Still connecting. Try again.");
    const now = Date.now();
    this.asked.push({ id: player.id, name: player.name, from: now, until: now + 45_000 });
    this.host.say(`${player.name} is asked to your table.`);
    this.draw();
  }

  private leave(player: { readonly id: string }) {
    if (!this.host.send({ _tag: "LeaveInvite", to: player.id })) this.tell("Still connecting. Try again.");
  }

  private list(listed: boolean) {
    this.host.send({ _tag: "ListMe", listed });
  }

  private answer(yes: boolean) {
    const { card } = this;
    if (!card) return;
    this.showCard(null);
    if (card.kind === "live") {
      this.live = this.live.filter((entry) => entry !== card);
      if (yes) {
        this.close();
        this.host.joinTable(card.invite.table);
        return;
      }
      this.host.send({ _tag: "DeclineInvite", invite: card.invite.invite });
    } else if (yes) {
      this.back = card.invites.length === 1 ? card.invites[0] : null;
      this.open();
      return;
    }
    this.showNext();
  }

  private block() {
    const { card } = this;
    const id = card?.kind === "live" ? card.invite.id : card?.invites[0]?.id;
    if (id) this.host.send({ _tag: "BlockPlayer", id });
    this.answer(false);
  }

  // "Invite Rohan back": to our table when they are here, and otherwise an invite left for them
  private inviteBack() {
    const { back } = this;
    if (!back) return;
    this.back = null;
    const player = this.players.find((entry) => entry.id === back.id);
    if (!player) return this.tell(resultWords("gone", back.name));
    if (player.status === "available") this.invite(player);
    else this.leave(player);
  }

  // --- drawing ---

  private status(text: string) {
    element("players-status").textContent = text;
  }

  private tell(text: string | null) {
    if (text) this.status(text);
  }

  private wasTold(): boolean {
    try {
      return localStorage.getItem(TOLD_KEY) !== null;
    } catch {
      return !this.note.isConnected;
    }
  }

  private told() {
    this.note.classList.add("hidden");
    try {
      localStorage.setItem(TOLD_KEY, "1");
    } catch {
      // told again next time
    }
  }

  private drawHome() {
    const some = (this.online ?? 0) > 0;
    this.homeButton.classList.toggle("someone", some);
    element("players-count").textContent = !some
      ? "See who plays"
      : this.online === 1 ? "1 player online" : `${this.online} players online`;
    element("players-offer").textContent = some ? "Invite someone to your table" : "Invite them, now or for later";
  }

  private draw() {
    if (!this.isOpen()) return;
    const state = JSON.stringify([this.players, this.you, this.asked, [...this.joined], this.loaded, this.model?.members, this.model?.lobbySeats,
      this.model?.lobbyAway, this.model?.isHost, this.model?.phase, this.next.map((entry) => entry.id)]);
    if (state === this.drawn) return;
    this.drawn = state;
    const focused = (document.activeElement as HTMLElement | null)?.dataset.player;
    this.drawTable();
    this.drawPeople();
    if (focused && !this.panel.contains(document.activeElement)) {
      const again = this.panel.querySelector<HTMLElement>(`[data-player="${focused}"]:not(:disabled)`);
      (again ?? element("players-title")).focus({ preventScroll: true });
    }
  }

  private drawTable() {
    const { model } = this;
    const members = this.atTable() && model ? model.members : [];
    const seats = members.length > 0 && model ? lobbySeats(members, this.self, model.lobbySeats) : [];
    const free = GUEST_VIEWS.filter((view) => !seats.some((seat) => seat.view === view && seat.member !== null));
    const waiting = new Map(this.asked.map((asked, index) => [free[index], asked]));
    const list = element("players-seats");
    list.replaceChildren(
      ...[0, 1, 2, 3].map((view) => {
        const item = tag("li", `pl-seat pl-seat-${view}`);
        const member = seats.find((seat) => seat.view === view)?.member ?? null;
        const asked = waiting.get(view as 1 | 2 | 3);
        if (view === 0) {
          const name = this.you?.name ?? (members.length > 0 ? playerProfile(this.self, members).displayName : "");
          item.append(ring("pyou", name || "You"), tag("b", "pl-name", "You"));
        } else if (member !== null) {
          const profile = playerProfile(member, members);
          const mark = ring(member, profile.displayName);
          if (profile.isBot) mark.textContent = profile.avatar;
          mark.append(tag("span", "pl-seal", "In"));
          const away = model?.lobbyAway?.includes(member) ?? false;
          item.append(mark, tag("b", "pl-name", profile.displayName), tag("i", "", away ? "away" : "at your table"));
        } else if (asked) {
          const mark = ring(asked.id, asked.name);
          runDown(mark, asked.from, asked.until);
          item.append(mark, tag("b", "pl-name", asked.name), tag("i", "pl-asked", "asked…"));
        } else {
          item.append(ring("pempty", "", "off"), tag("i", "", "empty seat"));
        }
        return item;
      })
    );
    const guests = members.length > 1;
    element("players-start").classList.toggle("hidden", !(guests && model?.isHost));
    element("players-start").textContent = members.length >= 4 ? "Start game" : "Start now, bots fill the rest";
    element("players-share").classList.toggle("hidden", members.length >= 4);
    element("players-share").classList.toggle("pl-quiet", guests);
  }

  private drawPeople() {
    const seated = new Set(this.asked.map((asked) => asked.id));
    const here = this.players.filter((player) => player.status !== "away" && !seated.has(player.id) && !(player.status === "at-table" && this.joined.has(player.id)));
    const recent = this.players.filter((player) => player.status === "away");
    const total = this.players.length - recent.length;
    element("players-here-count").textContent = total > 0 ? `${total} here` : "";
    element("players-nobody").textContent = !this.loaded
      ? "Looking around…"
      : total > 0 ? "" : "Nobody else is online just now. Leave an invite below, or bring a friend.";
    element("players-here").replaceChildren(
      ...here.map((player, index) => {
        const busy = BUSY[player.status];
        const item = tag("li", "");
        const card = button("pl-card", "", () => this.invite(player));
        card.disabled = busy !== undefined;
        card.dataset.player = player.id;
        card.setAttribute("aria-label", busy ? `${player.name}. ${busy}` : `Invite ${player.name}`);
        const suit = tag("span", `pl-suit${index % 2 ? " red" : ""}`, SUITS[index % 4] + "\uFE0E");
        card.append(suit, ring(player.id, player.name), tag("b", "pl-name", player.name));
        card.append(busy ? tag("i", "pl-busy", busy) : tag("span", "pl-do", "Invite"));
        item.append(card);
        return item;
      })
    );
    element("players-recent-title").classList.toggle("hidden", recent.length === 0);
    element("players-recent").replaceChildren(
      ...recent.map((player) => {
        const item = tag("li", "pl-row");
        const who = tag("span", "pl-who");
        who.append(
          tag("b", "pl-name", player.name),
          tag("i", "", agoWords(player.ago) + (player.together ? " · Played together" : ""))
        );
        item.append(ring(player.id, player.name, "off"), who);
        if (player.invited) item.append(tag("span", "pl-left", "Invite left"));
        else {
          const leave = button("pl-link", "Leave invite", () => this.leave(player));
          leave.dataset.player = player.id;
          leave.setAttribute("aria-label", `Leave an invite for ${player.name}`);
          item.append(leave);
        }
        return item;
      })
    );
    const listed = this.you?.listed ?? true;
    const toggle = element("players-listed");
    toggle.setAttribute("aria-checked", String(listed));
    toggle.textContent = listed ? "Other players can see me: on" : "Other players can see me: off";
  }

  // --- the card an invite arrives on ---

  // A live invite can come anywhere outside a match. The ones left for us wait for the start screen.
  private showNext() {
    if (this.card) return;
    const now = Date.now();
    this.live = this.live.filter((card) => card.from + card.invite.seconds * 1000 > now);
    if (this.live.length > 0) return this.showCard(this.live[0]);
    const home = !element("start-screen").classList.contains("hidden") && !this.isOpen();
    if (home && this.left.length > 0) {
      const invites = this.left;
      this.left = [];
      for (const { id } of invites) this.host.send({ _tag: "SeenLeftInvite", from: id });
      this.showCard({ kind: "left", invites });
    }
  }

  private showCard(card: Card | null) {
    this.card = card;
    this.cardLayer.classList.toggle("hidden", card === null);
    if (!card) return;
    const live = card.kind === "live";
    const first = live ? card.invite : card.invites[0];
    const others = live ? 0 : card.invites.length - 1;
    const mark = ring(first.id, first.name);
    if (live) runDown(mark, card.from, card.from + card.invite.seconds * 1000);
    element("invite-ring").replaceChildren(mark);
    const title = live
      ? `${first.name} invites you`
      : others === 0 ? `${first.name} wanted to play`
      : `${first.name} and ${others === 1 ? "one other" : `${others} others`} wanted to play`;
    const detail = live
      ? `${card.invite.target === 2 ? "Quick" : "Classic"} match · ${card.invite.seated} of 4 seated`
      : agoWords(card.invites[0].ago) + (card.invites[0].status === "away" ? "" : " · online now");
    element("invite-title").textContent = title;
    element("invite-detail").textContent = detail;
    element("invite-main").textContent = live ? "Sit down" : others === 0 ? `Invite ${inSentence(first.name)} back` : "See who's here";
    element("invite-other").textContent = live ? "Not now" : "Close";
    element("invite-block").textContent = `Stop invites from ${inSentence(first.name)}`;
    element("invite-block").classList.toggle("hidden", others > 0);
    this.host.chime();
    this.host.say(`${title}. ${detail}.`);
  }

  // the start screen is up again
  home() {
    this.showNext();
  }
}
