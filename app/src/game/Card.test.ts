import * as THREE from "three";
import { describe, expect, it } from "vitest";
import { Card } from "./Card";

const face = (card: Card) =>
  ((card.mesh.children[0] as THREE.Mesh).material as THREE.MeshBasicMaterial[])[4];

const card = () => new Card("spades", "J", new THREE.Texture(), new THREE.Texture());

describe("a card on the table", () => {
  it("shows its art in its own colours, whatever the light", () => {
    expect(face(card()).type).toBe("MeshBasicMaterial");
    expect(face(card()).color.getHex()).toBe(0xffffff);
  });

  it("is dimmed as on Android while it can't be played, and back to full after", () => {
    const dimmed = card();
    dimmed.setDimmed(true);
    const { r, g, b } = face(dimmed).color;
    expect([r, g, b]).toEqual([0.62, 0.62, expect.closeTo(0.589)]);
    dimmed.setDimmed(false);
    expect(face(dimmed).color.getHex()).toBe(0xffffff);
  });

  it("turns gold while it is winning the trick", () => {
    const winner = card();
    winner.setTrickWinner(true, 0);
    const { r, g, b } = face(winner).color;
    expect(r).toBeGreaterThan(b);
    expect(g).toBeGreaterThan(b);
    winner.setTrickWinner(false, 0);
    expect(face(winner).color.getHex()).toBe(0xffffff);
  });
});
