# How the game looks

Ink on paper, after Japanese brush painting: cream paper, brush-drawn cards, a lot of empty space, and one red. Read this
before adding anything a player sees. The mockup it began as is `assets-source/textures/zen-mockup-reference.png`.

## Colours

They are variables in `:root` of [`src/ui/feel.css`](src/ui/feel.css). Use those, and add a new one there rather than
writing a colour in place.

| Variable | For |
|---|---|
| `--paper`, `--paper-mid`, `--paper-dark` | Surfaces, from the lightest. Never pure white |
| `--ink`, `--ink-soft` | Text and strokes; less important text |
| `--red`, `--red-dark` | Your team, seals, the focus ring, the red suits |
| `--indigo` | The other team |
| `--green` | "Your turn", and done |
| `--line`, `--veil` | Thin lines; the page behind a dialog |

Gold belongs to winning: the rim of the card that takes a trick (`game/Card.ts`) and the match's result. The page behind the
table is a soft gradient of the three papers (`index.html`), and the 3D scene is transparent over it. No neon, no glow.

## Type

Cormorant Garamond, served from `public/fonts`, for everything, with the system's serif behind it. Numbers are as tall as
capitals (`lnum`, set once in `feel.css`).

## Cards

- The faces and the back are brush drawings on paper, with an ensō (an open brush circle) on the back.
- Corners are rounded by 0.08 of the card's width, as on Android (`game/CardShape.ts`).
- They are unlit, so their colours are the art's own. The scene's one light only casts their soft shadows.
- A card that can't be played is dimmed; the card that takes the trick grows a little.

## The table

The partner sits at the top and the opponents at the sides, each an ensō with a face in it. The trick lies in a cross in the
middle, and the hand is a fan at the bottom. The score is at the top. `game/TableLayout.ts` places it all at every window size.
The ensō of whoever's turn it is breathes, 1.4 s each way.

## Movement

- Calm, short and eased out. `game/GamePacing.ts` holds the lengths, by the player's speed setting.
- A few moments are loud on purpose, in ink rather than light: the red seal of a bid or a result, a card landing, the
  trump's reveal, a match won. Keep them rare.
- The game never waits for an effect, and Reduce motion turns the movement off.

## The files

The game loads the `.webp` files in `public/textures/`. Their sources are the `.png` files in `assets-source/textures/`,
which aren't deployed. Export again with `cwebp`: `-q 90 -m 6` for the cards (`zen-cards-sprite`), `-q 88` for the back
(`zen-card-back`), `-q 82 -resize 240 0` for its small copy, and `-q 85 -alpha_q 90 -resize 512 512` for the ensō. When the
card art changes, bake Android's atlas again too (`scripts/bake-atlas.mjs`).
