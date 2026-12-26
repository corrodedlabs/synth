// Names as people see them: any script, and emoji. The server decides what a name may be (names.rkt); here we
// only count and cut it the same way, so a letter with its marks, a conjunct like ക്ഷ or a family emoji is one.

export const NAME_LENGTH = 20;

const MARK = /^\p{M}+$/u;
const ENDS_IN_VIRAMA = /[\u094D\u09CD\u0ACD\u0B4D\u0C4D\u0D4D]\u200D?$/;
const LETTER = /^\p{Lo}/u;
const FLAG_HALF = /^[\u{1F1E6}-\u{1F1FF}]$/u;
// a skin tone, or one of the invisible letters that spell a flag such as Wales's
const TAIL = /^[\u{1F3FB}-\u{1F3FF}\u{E0020}-\u{E007F}\u200C\u200D]$/u;

// What Intl.Segmenter would give, near enough, for a browser without it.
function pieces(text: string): string[] {
  const found: string[] = [];
  for (const point of text) {
    const last = found[found.length - 1];
    const joins =
      last !== undefined &&
      (MARK.test(point) || TAIL.test(point) ||
        (last.endsWith("\u200D") && !LETTER.test(point)) ||
        (FLAG_HALF.test(point) && FLAG_HALF.test(last)));
    if (joins) found[found.length - 1] = last + point;
    else found.push(point);
  }
  return found;
}

export function characters(text: string): string[] {
  const parts = Intl.Segmenter
    ? Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(text), ({ segment }) => segment)
    : pieces(text);
  // Browsers differ on whether a conjunct is one character. The server says it is.
  const whole: string[] = [];
  for (const part of parts) {
    const last = whole[whole.length - 1];
    if (last !== undefined && ENDS_IN_VIRAMA.test(last) && LETTER.test(part)) whole[whole.length - 1] = last + part;
    else whole.push(part);
  }
  return whole;
}

// The letter, or emoji, in a player's ring.
export function monogram(name: string): string {
  return (characters(name.trim())[0] ?? "").toUpperCase();
}

// A name written from right to left (Arabic, Hebrew) would pull the words and numbers next to it out of order.
export function inSentence(name: string): string {
  return /[\u0590-\u08FF\uFB1D-\uFEFC]/.test(name) ? `\u2068${name}\u2069` : name;
}

// Keeps a name field to NAME_LENGTH characters: maxlength counts most scripts and every emoji as more than people
// see. Text still being composed is left alone, or the keyboard would lose its place.
export function limitName(input: HTMLInputElement) {
  const limit = () => {
    const typed = characters(input.value);
    if (typed.length <= NAME_LENGTH) return;
    const caret = input.selectionStart ?? input.value.length;
    input.value = typed.slice(0, NAME_LENGTH).join("");
    input.setSelectionRange(Math.min(caret, input.value.length), Math.min(caret, input.value.length));
  };
  input.addEventListener("input", (event) => {
    if (!(event as InputEvent).isComposing) limit();
  });
  input.addEventListener("compositionend", limit);
  input.addEventListener("change", limit);
}
