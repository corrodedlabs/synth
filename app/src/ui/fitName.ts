const SMALLEST = 10; // px

// A name breaks between its words, never inside one: where its longest word is too wide for the room it has, the
// letters come closer and then get smaller. What still doesn't fit ends in "…" (feel.css).
export function fitNames(root: ParentNode) {
  root.querySelectorAll<HTMLElement>(".player-display-name").forEach((name) => {
    const { style } = name;
    style.fontSize = "";
    style.letterSpacing = "";
    const tooWide = () => name.scrollWidth > name.clientWidth;
    if (!tooWide()) return;
    style.letterSpacing = "0";
    for (let size = Number.parseFloat(getComputedStyle(name).fontSize) - 0.5; tooWide() && size >= SMALLEST; size -= 0.5) {
      style.fontSize = `${size}px`;
    }
  });
}
