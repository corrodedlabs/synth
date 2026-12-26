// The hand as a row of real buttons, for the keyboard and for screen readers. The cards themselves are only a
// picture. Each button lies unseen over its card and lets the mouse and fingers through to it; the card with the
// focus is marked on the table.

export interface HandButton {
  readonly id: string;
  readonly name: string;
  readonly playable: boolean;
  readonly box: { readonly left: number; readonly top: number; readonly right: number; readonly bottom: number } | null;
}

export interface HandButtonActions {
  // the button was pressed
  readonly press: (id: string) => void;
  // placing cards by hand: move this card by so many places
  readonly move: (id: string, by: number) => void;
  readonly focused: (id: string | null) => void;
  readonly say: (text: string) => void;
}

export class HandButtons {
  private buttons = new Map<string, HTMLButtonElement>();
  private order: readonly string[] = [];
  // the one card that Tab stops at; the arrow keys go to the others
  private current: string | null = null;
  private arranging = false;
  private held: string | null = null; // the card being moved, while placing cards by hand

  constructor(private root: HTMLElement, private actions: HandButtonActions) {
    root.addEventListener("click", (event) => {
      const id = this.idOf(event.target);
      if (id === null) return;
      if (this.arranging) this.hold(this.held === id ? null : id);
      else actions.press(id);
    });
    root.addEventListener("focusin", (event) => {
      this.current = this.idOf(event.target);
      this.setTabStop();
      actions.focused(this.current);
    });
    root.addEventListener("focusout", () => actions.focused(null));
    root.addEventListener("keydown", (event) => {
      const id = this.idOf(event.target);
      if (id === null || event.altKey || event.ctrlKey || event.metaKey) return;
      const at = this.order.indexOf(id);
      const last = this.order.length - 1;
      const to = { ArrowLeft: at - 1, ArrowUp: at - 1, ArrowRight: at + 1, ArrowDown: at + 1, Home: 0, End: last }[event.key];
      if (to === undefined) return;
      event.preventDefault();
      const next = Math.max(0, Math.min(last, to));
      if (next === at) return;
      if (this.held === id) {
        actions.move(id, next - at);
        this.actions.say(`Place ${next + 1} of ${this.order.length}`);
      } else this.buttons.get(this.order[next])?.focus();
    });
  }

  // The button to go to: the one last used, or the first that can be played.
  target(): HTMLElement | null {
    const id = this.current ?? this.order.find((card) => this.buttons.get(card)?.ariaDisabled !== "true") ?? this.order[0];
    return (id !== undefined && this.buttons.get(id)) || null;
  }

  // Put the held card down; false if none was held.
  release(): boolean {
    if (this.held === null) return false;
    this.hold(null);
    return true;
  }

  render(cards: readonly HandButton[], arranging: boolean) {
    const active = this.idOf(document.activeElement);
    const wasAt = active === null ? -1 : this.order.indexOf(active);
    this.arranging = arranging;
    this.order = cards.map(({ id }) => id);
    this.root.setAttribute("aria-label", `Your hand, ${cards.length} card${cards.length === 1 ? "" : "s"}`);
    this.root.classList.toggle("hidden", cards.length === 0);
    for (const [id, button] of this.buttons) {
      if (this.order.includes(id)) continue;
      button.remove();
      this.buttons.delete(id);
    }
    if (this.held !== null && (!arranging || !this.buttons.has(this.held))) this.held = null;
    if (this.current !== null && !this.buttons.has(this.current)) this.current = null;

    cards.forEach((card, index) => {
      const button = this.buttons.get(card.id) ?? this.make(card.id);
      if (this.root.children[index] !== button) this.root.insertBefore(button, this.root.children[index] ?? null);
      set(button, "aria-label", arranging ? `${card.name}, place ${index + 1} of ${cards.length}` : card.name);
      set(button, "aria-disabled", arranging || card.playable ? null : "true");
      set(button, "aria-pressed", arranging ? String(this.held === card.id) : null);
      if (card.box) {
        const { left, top, right, bottom } = card.box;
        button.style.cssText = `left:${left}px;top:${top}px;width:${right - left}px;height:${bottom - top}px`;
      }
    });
    // The card with the focus has been played, or was moved within the row: the focus stays in the hand.
    if (wasAt >= 0 && cards.length > 0 && this.idOf(document.activeElement) === null) {
      const next = active !== null && this.buttons.has(active) ? active : this.order[Math.min(wasAt, cards.length - 1)];
      this.buttons.get(next)?.focus({ preventScroll: true });
    }
    this.setTabStop();
  }

  private hold(id: string | null) {
    this.held = id;
    for (const [card, button] of this.buttons) set(button, "aria-pressed", String(card === id));
    this.actions.say(id === null ? "Put down" : "Picked up. The arrow keys move it.");
  }

  private setTabStop() {
    const stop = this.target();
    for (const button of this.buttons.values()) button.tabIndex = button === stop ? 0 : -1;
  }

  private make(id: string): HTMLButtonElement {
    const button = document.createElement("button");
    button.type = "button";
    button.dataset.card = id;
    this.buttons.set(id, button);
    return button;
  }

  private idOf(target: EventTarget | null): string | null {
    const button = target instanceof HTMLElement && this.root.contains(target) ? target.closest<HTMLElement>("[data-card]") : null;
    return button?.dataset.card ?? null;
  }
}

function set(element: HTMLElement, attribute: string, value: string | null) {
  if (value === null) element.removeAttribute(attribute);
  else if (element.getAttribute(attribute) !== value) element.setAttribute(attribute, value);
}
