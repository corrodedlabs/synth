import * as THREE from "three";
import { describe, expect, it } from "vitest";
import { Card } from "./Card";
import { CARD_GEOMETRY } from "./CardShape";

const face = (card: Card) =>
  ((card.mesh.children[0] as THREE.Mesh).material as THREE.MeshBasicMaterial[])[1];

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

  it("keeps its colours while it is winning the trick, inside a thin rim, and drops the rim after", () => {
    const winner = card();
    winner.setTrickWinner(true, 0);
    expect(face(winner).color.getHex()).toBe(0xffffff);
    expect(winner.mesh.children).toHaveLength(2);
    expect(winner.mesh.scale.x).toBeCloseTo(1.08);
    winner.cancelPresentation();
    expect(winner.mesh.children).toHaveLength(1);
    expect(winner.mesh.scale.x).toBe(1);
  });
});

describe("a card's shape", () => {
  const { position, uv } = CARD_GEOMETRY.attributes;
  const vertices = (material: number) => {
    const group = CARD_GEOMETRY.groups.find((g) => g.materialIndex === material)!;
    return Array.from({ length: group.count }, (_, i) => {
      const at = group.start + i;
      return { x: position.getX(at), y: position.getY(at), z: position.getZ(at), u: uv.getX(at), v: uv.getY(at) };
    });
  };

  it("keeps the card's size, with corners of 0.08 of its width as on Android", () => {
    CARD_GEOMETRY.computeBoundingBox();
    const size = CARD_GEOMETRY.boundingBox!.getSize(new THREE.Vector3());
    expect([size.x, size.y, size.z]).toEqual([expect.closeTo(0.6), expect.closeTo(0.9), expect.closeTo(0.005)]);
    const radius = 0.08 * 0.6;
    for (const { x, y } of vertices(1)) {
      const [dx, dy] = [Math.abs(x) - (0.3 - radius), Math.abs(y) - (0.45 - radius)];
      if (dx > 1e-6 && dy > 1e-6) expect(Math.hypot(dx, dy)).toBeCloseTo(radius);
    }
    expect(vertices(1).some(({ x, y }) => Math.abs(x) > 0.299 && Math.abs(y) > 0.449)).toBe(false);
  });

  it("lays the whole picture on each face, the right way round", () => {
    for (const { x, y, z, u, v } of vertices(1)) {
      expect(z).toBeGreaterThan(0);
      expect([u, v]).toEqual([expect.closeTo(x / 0.6 + 0.5), expect.closeTo(y / 0.9 + 0.5)]);
    }
    for (const { x, y, z, u, v } of vertices(2)) {
      expect(z).toBeLessThan(0);
      expect([u, v]).toEqual([expect.closeTo(0.5 - x / 0.6), expect.closeTo(y / 0.9 + 0.5)]);
    }
  });
});
