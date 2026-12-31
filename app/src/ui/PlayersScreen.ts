// Who is here, and inviting them: the players screen, with who plays with whom at the player's table and a list of
// everyone else under it, and the box an invite arrives in. The server decides who is shown, who can be asked, and when an invite is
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
  readonly makePartner: (member: string) => void;
  readonly kick: (member: string) => void;
  readonly shareTable: (roomName: string) => void;
  // the name our next table will have
  readonly nextTable: () => string;
  readonly chime: () => void;
  readonly say: (text: string) => void;
}

const REFRESH_MS = 15_000;
// the seats in the order the server gives them to people: our partner's, then the others'
const GUEST_VIEWS = [2, 3, 1] as const;
const ROLES = ["", "Opponent", "Partner", "Opponent"] as const;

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
    case "gone":
      return "They can't be invited any more.";
    default:
      return null;
  }
}

// the same for a name wherever it shows
function accentOf(name: string): string {
  let hash = 0;
  for (const character of name) hash = (hash * 31 + character.charCodeAt(0)) >>> 0;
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

// A disc with their initial in it.
function disc(name: string): HTMLElement {
  const made = tag("span", "pl-disc", name ? monogram(name) : "");
  made.setAttribute("aria-hidden", "true");
  made.style.setProperty("--who", accentOf(name));
  return made;
}

interface Asked {
  readonly id: string;
  readonly name: string;
}

type Card =
  | { readonly kind: "live"; readonly invite: Extract<PlayerEvent, { _tag: "Invited" }>; readonly from: number }
  | { readonly kind: "left"; readonly invites: readonly WaitingInvite[] };

export class PlayersScreen {
  private panel = element("players-panel");
  private homeButton = element("players-button");
  private cardLayer = element("invite-card");
  private players: readonly PlayerEntry[] = [];
  private you: { readonly name: string | null } | null = null;
  private loaded = false;
  private asked: Asked[] = [];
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
    element("invite-main").addEventListener("click", () => this.answer(true));
    element("invite-other").addEventListener("click", () => this.answer(false));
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
      if (!wasAtTable || model.members.length !== before.size) this.refresh(); // the list leaves out who sits here
      const newcomer = wasAtTable && model.members.find((member) => !before.has(member));
      if (newcomer && this.isOpen()) this.host.chime();
      const waiting = this.next;
      this.next = [];
      for (const player of waiting) this.invite(player);
    } else {
      this.asked = [];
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
    this.asked.push({ id: player.id, name: player.name });
    this.host.say(`${player.name} is asked to your table.`);
    this.draw();
  }

  private leave(player: { readonly id: string }) {
    if (!this.host.send({ _tag: "LeaveInvite", to: player.id })) this.tell("Still connecting. Try again.");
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

  // "Invite Rohan back": to our table when they are here, and otherwise an invite left for them
  private inviteBack() {
    const { back } = this;
    if (!back) return;
    this.back = null;
    const player = this.players.find((entry) => entry.id === back.id);
    // Someone away too long to be in the list can still be left one. The server says if they can't.
    if (player?.status === "available") this.invite(player);
    else this.leave(back);
  }

  // --- drawing ---

  private status(text: string) {
    element("players-status").textContent = text;
  }

  private tell(text: string | null) {
    if (text) this.status(text);
  }

  private drawHome() {
    const some = (this.online ?? 0) > 0;
    this.homeButton.classList.toggle("someone", some);
    element("players-count").textContent = !some
      ? "Invite players"
      : this.online === 1 ? "1 player online" : `${this.online} players online`;
  }

  private draw() {
    if (!this.isOpen()) return;
    const state = JSON.stringify([this.players, this.you, this.asked, this.loaded, this.model?.members, this.model?.lobbySeats,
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

  // Us and our partner, against the other two.
  private drawTable() {
    const { model } = this;
    const members = this.atTable() && model ? model.members : [];
    const seats = members.length > 0 && model ? lobbySeats(members, this.self, model.lobbySeats) : [];
    const memberAt = (view: number) => seats.find((seat) => seat.view === view)?.member ?? null;
    const free = GUEST_VIEWS.filter((view) => memberAt(view) === null);
    const waiting = new Map(this.asked.map((asked, index) => [free[index], asked]));
    element("players-seats").replaceChildren(
      ...([0, ...GUEST_VIEWS] as const).map((view) => {
        const item = tag("li", "pl-seat");
        const add = (mark: HTMLElement, name: string, under: string) =>
          item.append(mark, tag("b", "pl-name", name), tag("span", "pl-under", under));
        const member = memberAt(view);
        const asked = view === 0 ? undefined : waiting.get(view);
        if (view === 0) {
          const name = this.you?.name ?? (members.length > 0 ? playerProfile(this.self, members).displayName : "");
          add(disc(name || "You"), "You", "");
        } else if (member !== null) {
          const profile = playerProfile(member, members);
          const mark = disc(profile.displayName);
          if (profile.isBot) mark.textContent = profile.avatar;
          const away = model?.lobbyAway?.includes(member) ?? false;
          add(mark, profile.displayName, away ? "Away" : ROLES[view]);
          if (view !== 2 && model?.isHost && model.lobbySeats) {
            const move = button("pl-link", "Make partner", () => this.host.makePartner(member));
            move.setAttribute("aria-label", `Make ${profile.displayName} your partner`);
            item.append(move);
          }
          if (model?.isHost) {
            const remove = button("pl-link pl-remove", "Remove", () => this.host.kick(member));
            remove.setAttribute("aria-label", `Remove ${profile.displayName}`);
            item.append(remove);
          }
        } else if (asked) {
          const mark = disc(asked.name);
          mark.classList.add("asked");
          add(mark, asked.name, "Asked…");
        } else {
          const mark = disc("");
          mark.classList.add("empty");
          item.append(mark, tag("span", "pl-under", ROLES[view]));
          item.setAttribute("aria-label", `${ROLES[view]}: empty seat`);
        }
        return item;
      })
    );
    const guests = members.length > 1;
    element("players-start").classList.toggle("hidden", !(guests && model?.isHost));
    element("players-share").classList.toggle("hidden", members.length >= 4);
    element("players-share").classList.toggle("pl-quiet", guests);
  }

  // Everyone who isn't at our table: those who are here first, as the server sends them.
  private drawPeople() {
    const here = this.players.filter((player) => player.status !== "away");
    const away = this.players.filter((player) => player.status === "away");
    element("players-nobody").textContent = !this.loaded
      ? "Looking around…"
      : this.players.length > 0 ? "" : "Nobody else is online. Share a link to bring a friend.";
    element("players-list").replaceChildren(
      ...[...here, ...away].map((player) => {
        const isAway = player.status === "away";
        const busy = BUSY[player.status];
        const asked = this.asked.some((entry) => entry.id === player.id) || this.next.some((entry) => entry.id === player.id);
        const item = tag("li", `pl-row${isAway ? " away" : ""}`);
        const who = tag("span", "pl-who");
        const doing = isAway
          ? player.invited ? "Will see it next time" : `Here ${agoWords(player.ago)}`
          : busy ?? "Online";
        who.append(tag("b", "pl-name", player.name), tag("span", `pl-under${isAway || busy ? "" : " online"}`, doing));
        item.append(disc(player.name), who);
        if (asked || (isAway && player.invited)) item.append(tag("span", "pl-done", asked ? "Asked…" : "Invited"));
        else if (!busy) {
          const ask = button("pl-invite", "Invite", () => (isAway ? this.leave(player) : this.invite(player)));
          ask.dataset.player = player.id;
          ask.setAttribute("aria-label", `Invite ${player.name}`);
          item.append(ask);
        }
        return item;
      })
    );
  }

  // --- the box an invite arrives in ---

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
    const title = live
      ? `${first.name} invites you`
      : others === 0 ? `${first.name} wanted to play`
      : `${first.name} and ${others === 1 ? "one other" : `${others} others`} wanted to play`;
    const detail = live
      ? `${card.invite.target === 2 ? "Quick" : "Classic"} match · ${card.invite.seated} of 4 seated`
      : agoWords(card.invites[0].ago) + (card.invites[0].status === "away" ? "" : " · online now");
    element("invite-title").textContent = title;
    element("invite-detail").textContent = detail;
    element("invite-main").textContent = live ? "Join" : others === 0 ? `Invite ${inSentence(first.name)} back` : "See who's here";
    element("invite-other").textContent = live ? "Not now" : "Close";
    this.host.chime();
    this.host.say(`${title}. ${detail}.`);
  }

  // the start screen is up again
  home() {
    this.showNext();
  }
}
