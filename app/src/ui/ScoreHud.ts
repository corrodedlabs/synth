import { fitNames } from "./fitName";
import type { Suit } from "../game/GameModel";
import { bidOwnerLabel, handProgress, lineFraction, pipRow, scoreText, type PipRow } from "./HudModel";

const SUIT_GLYPHS: Record<Suit, string> = {
  hearts: "♥︎",
  diamonds: "♦︎",
  clubs: "♣︎",
  spades: "♠︎",
};

export const suitGlyph = (suit: Suit) => SUIT_GLYPHS[suit];
export const suitIsRed = (suit: Suit) => suit === "hearts" || suit === "diamonds";

export interface HudTrump {
  // nothing on the table yet: no trump has been chosen
  readonly placed: boolean;
  readonly suit: Suit | null;
  readonly exposed: boolean;
}

export interface HudView {
  readonly matchUs: number;
  readonly matchThem: number;
  readonly target: number;
  readonly ourPoints: number;
  readonly theirPoints: number;
  readonly bid: number | null;
  readonly bidder: number | null;
  readonly bidderName: string | null;
  readonly trump: HudTrump;
}

// The top bar's score, hand line and contract, drawn from plain values. Safe
// to call as often as you like: it only touches what changed, so a pip or the
// brush line can animate without being rebuilt underneath itself.
export class ScoreHud {
  private root = document.getElementById("score-display") as HTMLElement;
  private usRow = document.getElementById("pips-us") as HTMLElement;
  private themRow = document.getElementById("pips-them") as HTMLElement;
  private progress = document.getElementById("hand-progress") as HTMLElement;
  private fill = document.getElementById("brush-fill") as unknown as SVGPathElement;
  private fillThem = document.getElementById("brush-fill-them") as unknown as SVGPathElement;
  private notch = document.getElementById("brush-notch") as unknown as SVGPathElement;
  private hpUs = document.getElementById("hp-us") as HTMLElement;
  private hpThem = document.getElementById("hp-them") as HTMLElement;
  private contract = document.getElementById("contract") as HTMLElement;
  private seal = document.getElementById("bid-seal") as HTMLElement;
  private whose = document.getElementById("contract-whose") as HTMLElement;
  private mini = document.getElementById("trump-indicator") as HTMLElement;

  render(view: HudView) {
    this.renderRow(this.usRow, pipRow(view.matchUs, view.target));
    this.renderRow(this.themRow, pipRow(view.matchThem, view.target));

    const bidIsOurs = view.bidder === 0 || view.bidder === 2;
    const hasBid = view.bid !== null;
    const progress = handProgress(view.ourPoints, view.theirPoints, view.bid, bidIsOurs);
    this.progress.classList.toggle("hidden", progress === null);
    if (progress !== null) {
      const ourFraction = lineFraction(view.ourPoints);
      const theirFraction = lineFraction(view.theirPoints);
      this.fill.setAttribute("stroke-dasharray", `${ourFraction} 1`);
      this.fill.classList.toggle("empty", ourFraction === 0);
      this.fillThem.setAttribute("stroke-dasharray", `${theirFraction} 1`);
      this.fillThem.classList.toggle("empty", theirFraction === 0);
      this.notch.style.visibility = "visible";
      this.notch.setAttribute("stroke", bidIsOurs ? "#a33c2e" : "#2f5878");
      this.notch.setAttribute("d", `M${2 + progress.notchFraction * 172} 1v13`);

      const renderSide = (el: HTMLElement, pts: number, bidGoal: number | null, clinched: boolean) => {
        el.classList.toggle("bidder", bidGoal !== null);
        el.classList.toggle("clinched", clinched);
        if (bidGoal !== null) {
          const goal = document.createElement("span");
          goal.className = "hp-goal";
          goal.textContent = `/${bidGoal}`;
          el.replaceChildren(String(pts), goal);
        } else {
          el.textContent = String(pts);
        }
      };
      renderSide(this.hpUs, view.ourPoints, bidIsOurs ? view.bid : null, progress.ourClinched);
      renderSide(this.hpThem, view.theirPoints, bidIsOurs ? null : view.bid, progress.theirClinched);
    }

    this.root.setAttribute(
      "aria-label",
      `Match: you ${scoreText(view.matchUs)}, them ${scoreText(view.matchThem)}, first to ${view.target}.` +
        (progress !== null
          ? ` This hand: you ${view.ourPoints} of ${progress.ourGoal}, them ${view.theirPoints} of ${progress.theirGoal}.`
          : "")
    );

    this.contract.classList.toggle("empty", !hasBid);
    this.seal.textContent = view.bid === null ? "" : String(view.bid);
    const whose = bidOwnerLabel(view.bidder, view.bidderName);
    if (this.whose.textContent !== whose) {
      this.whose.textContent = whose;
      fitNames(document);
    }
    this.whose.classList.toggle("ours", hasBid && bidIsOurs);
    this.renderTrump(view.trump);
  }

  // The pip a point flying in from the result should aim for: the last one
  // filled on that team's row, or the row itself if none are.
  pipFor(team: "us" | "them"): HTMLElement {
    const row = team === "us" ? this.usRow : this.themRow;
    const filled = row.querySelectorAll<HTMLElement>(".pip.on");
    return filled[filled.length - 1] ?? row;
  }

  trumpCard(): HTMLElement {
    return this.mini;
  }

  bidSeal(): HTMLElement {
    return this.seal;
  }

  private renderRow(row: HTMLElement, pips: PipRow) {
    const existing = row.querySelectorAll<HTMLElement>(".pip");
    if (existing.length !== pips.total) {
      row.replaceChildren(
        ...Array.from({ length: pips.total }, () => {
          const pip = document.createElement("i");
          pip.className = "pip";
          return pip;
        })
      );
    }
    row.querySelectorAll<HTMLElement>(".pip").forEach((pip, index) => {
      pip.classList.toggle("on", index < pips.filled);
    });
    let number = row.querySelector<HTMLElement>(".pip-number");
    if (!number) {
      number = document.createElement("span");
      number.className = "pip-number";
      row.append(number);
    }
    number.textContent = pips.number;
  }

  private renderTrump({ placed, suit, exposed }: HudTrump) {
    this.mini.classList.toggle("unset", !placed);
    const faceUp = placed && exposed && suit !== null;
    this.mini.classList.toggle("face-down", placed && !faceUp);
    this.mini.replaceChildren();
    this.mini.removeAttribute("title");
    if (!placed) return;
    if (faceUp && suit) {
      const glyph = document.createElement("span");
      glyph.className = suitIsRed(suit) ? "red-suit" : "black-suit";
      glyph.textContent = suitGlyph(suit);
      this.mini.append(glyph);
      this.mini.setAttribute("aria-label", `Trump: ${suit}`);
    } else if (suit) {
      const note = document.createElement("span");
      note.className = `known-suit ${suitIsRed(suit) ? "red-suit" : "black-suit"}`;
      note.textContent = suitGlyph(suit);
      this.mini.append(note);
      this.mini.title = "Trump is hidden from the table: only you know it";
      this.mini.setAttribute("aria-label", `Trump: ${suit}, still hidden from the table`);
    } else {
      this.mini.setAttribute("aria-label", "Trump: hidden");
    }
  }
}
