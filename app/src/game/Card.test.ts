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

  it("is clearly darker while it can't be played, and back to full after", () => {
    const dimmed = card();
    dimmed.setDimmed(true);
    expect(face(dimmed).color.getHSL({ h: 0, s: 0, l: 0 }, THREE.SRGBColorSpace).l).toBeLessThan(0.6);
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
