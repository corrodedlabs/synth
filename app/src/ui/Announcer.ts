import type { News } from "./spoken";

// Says what happens at the table to a screen reader, in order and no faster than it can be read: whatever comes
// while the last piece is still being spoken waits, and is said in one go. When too much has gathered, the older
// minor news (a card thrown at a trick) is left out.

const GATHER_MS = 120;
const LONG = 170; // characters: about ten seconds of speech
const KEPT = 20; // lines a player can go back to

export const readingMs = (text: string) => Math.min(4_500, 500 + text.length * 50);

export function gathered(waiting: readonly News[]): string {
  const news = [...waiting];
  const length = () => news.reduce((sum, { text }) => sum + text.length + 1, 0);
  while (length() > LONG) {
    const minor = news.findIndex((item) => item.minor);
    if (minor < 0) break;
    news.splice(minor, 1);
  }
  return news.map(({ text }) => (/[.!?…]$/.test(text) ? text : `${text}.`)).join(" ");
}

export class Announcer {
  private waiting: News[] = [];
  private timer: number | null = null;
  private quietAt = 0;

  // log: a polite live region that keeps what was said; urgent: one that interrupts
  constructor(private log: HTMLElement, private urgent: HTMLElement) {}

  say(news: News | string | null) {
    if (!news) return;
    this.waiting.push(typeof news === "string" ? { text: news } : news);
    if (this.timer !== null) return;
    this.timer = window.setTimeout(() => this.speak(), Math.max(GATHER_MS, this.quietAt - Date.now()));
  }

  // Answered before it was said.
  answered() {
    this.waiting = this.waiting.filter(({ ask }) => !ask);
  }

  // For what can't wait its turn. Written afresh, so the same words are said again another time.
  sayNow(text: string) {
    const line = document.createElement("p");
    line.textContent = text;
    this.urgent.replaceChildren(line);
  }

  // A new place: what was about to be said is about the old one.
  clear() {
    if (this.timer !== null) window.clearTimeout(this.timer);
    this.timer = null;
    this.waiting = [];
    this.quietAt = 0;
    this.log.replaceChildren();
    this.urgent.replaceChildren();
  }

  private speak() {
    this.timer = null;
    if (this.waiting.length === 0) return;
    const line = document.createElement("p");
    line.textContent = gathered(this.waiting);
    this.waiting = [];
    this.quietAt = Date.now() + readingMs(line.textContent);
    this.log.append(line);
    while (this.log.childElementCount > KEPT) this.log.firstElementChild?.remove();
  }
}
