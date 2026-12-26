import * as THREE from "three";

// The size of a card, and its corners as the Android table rounds them: 0.08 of
// its width (draw_card in native/src/main.c).
export const CARD_WIDTH = 0.6;
export const CARD_HEIGHT = 0.9;
export const CARD_CORNER = 0.08 * CARD_WIDTH;
const THICKNESS = 0.005;

function outline(): THREE.Shape {
  const [x, y, r] = [CARD_WIDTH / 2, CARD_HEIGHT / 2, CARD_CORNER];
  return new THREE.Shape()
    .absarc(x - r, y - r, r, 0, Math.PI / 2, false)
    .absarc(r - x, y - r, r, Math.PI / 2, Math.PI, false)
    .absarc(r - x, r - y, r, Math.PI, Math.PI * 1.5, false)
    .absarc(x - r, r - y, r, Math.PI * 1.5, Math.PI * 2, false);
}

function buildCard(): THREE.BufferGeometry {
  const geometry = new THREE.ExtrudeGeometry(outline(), {
    depth: THICKNESS,
    bevelEnabled: false,
    curveSegments: 8,
  }).translate(0, 0, -THICKNESS / 2);
  // The extrusion lays down its back, then its front, then its sides. Each face
  // takes its whole picture, the back's turned round to read from behind.
  const [faces, sides] = geometry.groups;
  const half = faces.count / 2;
  const { position, uv } = geometry.attributes;
  for (let index = 0; index < faces.count; index++) {
    const x = position.getX(index) / CARD_WIDTH;
    uv.setXY(index, 0.5 + (index < half ? -x : x), 0.5 + position.getY(index) / CARD_HEIGHT);
  }
  geometry.clearGroups();
  geometry.addGroup(sides.start, sides.count, 0);
  geometry.addGroup(half, half, 1);
  geometry.addGroup(0, half, 2);
  return geometry;
}

// Shared by every card. The materials go: sides, front, back.
export const CARD_GEOMETRY = buildCard();

// Just the shape, flat: laid under a card a little larger, it makes a rim.
export const CARD_OUTLINE = new THREE.ShapeGeometry(outline(), 8);
