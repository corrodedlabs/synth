// Where the keyboard is, as panels come and go. It only ever moves the focus of someone playing by keyboard or
// screen reader, never out of a text field, and never under a finger already pressing a key.

interface Panel {
  readonly id: string;
  // what to go to when it opens: the first of these that shows
  readonly first: string;
  // a dialog keeps the focus until it is closed
  readonly dialog?: boolean;
}

// The one on top first.
const PANELS: readonly Panel[] = [
  { id: "notice", first: "#notice-main", dialog: true },
  { id: "invite-card", first: "#invite-main", dialog: true },
  { id: "help-panel", first: "#help-title", dialog: true },
  { id: "leaderboard-panel", first: "#standings-title", dialog: true },
  { id: "abandon-panel", first: "#abandon-text" },
  { id: "reconnect-panel", first: "#reconnect-title" },
  { id: "result-panel", first: "#next-hand, #play-again, #result-seal" },
  { id: "bid-panel", first: '#bid-chips [aria-pressed="true"]' },
  { id: "trump-panel", first: "[data-suit]" },
  { id: "search-panel", first: "#search-title" },
  { id: "players-panel", first: "#players-title" },
  { id: "lobby-panel", first: "#lobby-title" },
  { id: "start-screen", first: "#play-online, #create-button" },
];
// Folded out by a button, and gone back to it when closed.
const POPOVERS: ReadonlyArray<readonly [panel: string, trigger: string]> = [
  ["menu-panel", "menu-button"],
  ["emote-strip", "emote-button"],
  ["arrange-panel", "arrange-button"],
];
// These come and go inside a panel, or on the table.
const PARTS = ["expose-button", "next-hand", "result-claim", "friends-setup", "arrange-button"];

const FOCUSABLE = 'button:not(:disabled), a[href], input, [tabindex="0"]';
// A key meant for what had the focus a moment ago must not press what has it now.
const SETTLE_MS = 600;

const NAVIGATION = new Set([
  "Tab", "Enter", " ", "Escape", "ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End",
]);

const byId = (id: string) => document.getElementById(id);
const shows = (element: Element | null): element is HTMLElement =>
  element instanceof HTMLElement &&
  element.isConnected &&
  element.getClientRects().length > 0 &&
  getComputedStyle(element).visibility !== "hidden";
const typing = (element: Element | null) => element instanceof HTMLInputElement && shows(element);
const presses = (event: KeyboardEvent) => event.key === "Enter" || event.key === " ";

export class FocusKeeper {
  private byKeyboard = false;
  private pointerAt = 0;
  private last: HTMLElement | null = null;
  private opener: HTMLElement | null = null; // of the dialog that is up
  private top: Panel | null = null;
  private popover: HTMLElement | null = null;
  private movedAt = 0;
  private put: HTMLElement | null = null; // where we moved the focus, until the player does something there

  // hand: the card to go to, while there are any
  constructor(private hand: () => HTMLElement | null, private escape: () => void) {
    document.addEventListener("keydown", (event) => this.onKey(event), true);
    document.addEventListener("pointerdown", (event) => this.onPointer(event), true);
    // A screen reader presses a button without a pointer or a key.
    document.addEventListener(
      "click",
      (event) => {
        if (event.isTrusted && event.detail === 0 && Date.now() - this.pointerAt > 1_000) this.byKeyboard = true;
      },
      true
    );
    document.addEventListener("focusin", (event) => {
      this.last = event.target as HTMLElement;
    });
    const observer = new MutationObserver(() => this.update());
    for (const id of [...PANELS.map((panel) => panel.id), ...POPOVERS.flat(), ...PARTS]) {
      const element = byId(id);
      if (element) observer.observe(element, { attributes: true, attributeFilter: ["class"] });
    }
    this.top = this.onTop();
  }

  // Is this player at the keyboard, or listening?
  get active(): boolean {
    return this.byKeyboard;
  }

  // It is our turn to play a card.
  toHand() {
    if (this.byKeyboard && this.top === null && this.idle(null) && !this.inHand()) this.moveTo(this.hand());
  }

  private onTop(): Panel | null {
    return PANELS.find(({ id }) => shows(byId(id))) ?? null;
  }

  private inHand(): boolean {
    return byId("hand-cards")?.contains(document.activeElement) ?? false;
  }

  // Nothing would be lost by moving on from here.
  private idle(left: Panel | null): boolean {
    const at = document.activeElement;
    if (at === null || at === document.body || !shows(at)) return true;
    if (at === this.put) return true;
    if (typing(at) || (this.popover !== null && shows(this.popover))) return false;
    return this.inHand() || at.getAttribute("tabindex") === "-1" || (left !== null && (byId(left.id)?.contains(at) ?? false));
  }

  private update() {
    const left = this.top;
    const top = this.onTop();
    this.top = top;
    const was = this.popover;
    const folded = was !== null && was.classList.contains("hidden");
    const opened = POPOVERS.map(([id]) => byId(id)).find((panel) => shows(panel)) ?? null;
    const unfolded = opened !== null && opened !== was;
    this.popover = opened;
    const trigger = folded ? byId(POPOVERS.find(([id]) => id === was.id)?.[1] ?? "") : null;
    if (top?.dialog && top !== left && !left?.dialog) this.opener = trigger ?? this.last;
    if (!this.byKeyboard) return;

    if (unfolded) return this.moveTo(opened.querySelector<HTMLElement>("button:not(:disabled):not(.hidden)"));
    if (top !== left) {
      if (left?.dialog && !top?.dialog && this.idle(left)) {
        // back to what opened it, unless the table now asks for something
        const prompt = top !== null && ["abandon-panel", "result-panel", "bid-panel", "trump-panel"].includes(top.id);
        if (!prompt && shows(this.opener)) return this.moveTo(this.opener);
      }
      if (this.idle(left)) return this.home(null);
      return;
    }
    if (document.activeElement === document.body || !shows(document.activeElement)) this.home(trigger);
  }

  // The place to be when the focus has nowhere of its own.
  private home(trigger: HTMLElement | null) {
    const { top } = this;
    const arranging = byId("arrange-button")?.classList.contains("active");
    if (trigger && shows(trigger) && !arranging && (top === null || top.id === "result-panel")) return this.moveTo(trigger);
    if (top === null) return this.moveTo(this.hand() ?? byId("menu-button"));
    const choices = top.first.split(", ").flatMap((selector) => [...(byId(top.id)?.querySelectorAll<HTMLElement>(selector) ?? [])]);
    this.moveTo(choices.find((element) => shows(element)) ?? null);
  }

  private moveTo(element: HTMLElement | null) {
    if (!element || element === document.activeElement) return;
    this.movedAt = Date.now();
    this.put = element;
    element.focus({ preventScroll: element.closest("#start-screen") === null });
  }

  private onPointer(event: PointerEvent) {
    this.pointerAt = Date.now();
    this.byKeyboard = false;
    // the mark on the card goes with the keyboard
    if (this.inHand() && !byId("hand-cards")?.contains(event.target as Node)) (document.activeElement as HTMLElement).blur();
  }

  private onKey(event: KeyboardEvent) {
    if (NAVIGATION.has(event.key)) this.byKeyboard = true;
    this.put = null;
    const at = document.activeElement;
    if (presses(event) && !typing(at) && (event.repeat || Date.now() - this.movedAt < SETTLE_MS)) {
      event.preventDefault();
      event.stopPropagation();
    } else if (event.key === "Escape") this.escape();
    else if (event.key === "Tab") this.keepInDialog(event);
    else this.walk(event);
  }

  private keepInDialog(event: KeyboardEvent) {
    const dialog = this.top?.dialog ? byId(this.top.id) : null;
    if (!dialog) return;
    const stops = [...dialog.querySelectorAll<HTMLElement>(FOCUSABLE)].filter((stop) => shows(stop) && stop.tabIndex >= 0);
    if (stops.length === 0) return event.preventDefault();
    const at = stops.indexOf(document.activeElement as HTMLElement);
    const inside = dialog.contains(document.activeElement);
    const edge = event.shiftKey ? at <= 0 : at === stops.length - 1;
    if (inside && !edge) return;
    event.preventDefault();
    stops[event.shiftKey ? stops.length - 1 : 0].focus();
  }

  // The arrow keys go through a menu and the trump cards.
  private walk(event: KeyboardEvent) {
    const group = document.activeElement?.closest<HTMLElement>("#menu-panel, #emote-strip, #arrange-panel, #trump-cards");
    if (!group) return;
    const items = [...group.querySelectorAll<HTMLButtonElement>("button:not(:disabled)")].filter((item) => shows(item));
    const at = items.indexOf(document.activeElement as HTMLButtonElement);
    const { length } = items;
    const to = {
      ArrowDown: at + 1, ArrowRight: at + 1, ArrowUp: at - 1 + length, ArrowLeft: at - 1 + length, Home: 0, End: length - 1,
    }[event.key];
    if (to === undefined || length === 0) return;
    event.preventDefault();
    items[to % length].focus();
  }
}
