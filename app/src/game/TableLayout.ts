import * as THREE from "three";

export type TableSeat = 0 | 1 | 2 | 3;
export type OpponentSeat = 1 | 2 | 3;

export interface ScreenPoint {
  readonly x: number;
  readonly y: number;
}

export interface ResponsiveTableLayout {
  readonly viewport: { readonly width: number; readonly height: number };
  readonly opponentSeats: Record<OpponentSeat, ScreenPoint>;
  readonly playedCards: Record<TableSeat, ScreenPoint>;
  readonly handCenter: ScreenPoint;
  readonly handWidthScale: number;
  readonly handCardScale: number;
  readonly tableCardScale: number;
  // How far under the table's cards their shadows fall. The cards of a short window are small, and shadows as
  // far below them as elsewhere would lie beside them.
  readonly shadowY: number;
  // The width of a seat's ring. The partner's name sits beside theirs, so their
  // card can lie just under it.
  readonly markerSize: number;
}

const clamp = (value: number, minimum: number, maximum: number) =>
  Math.min(maximum, Math.max(minimum, value));

const SHORT_HEIGHT = 550;

// A phone on its side. The same line is drawn in three other places, and they only fit together while it is the
// same in all of them: the (max-height: 550.49px) and (orientation: landscape) media queries in ui/feel.css and
// index.html, SHORT_LANDSCAPE in Android's PlayOverlay.kt, and short_landscape in native/src/table.c.
export function isShortLandscape(width: number, height: number): boolean {
  return height <= SHORT_HEIGHT && width > height;
}

// A single screen-space composition for the whole table. DOM identities and
// Three.js cards consume these same anchors, so resizing cannot make a seat
// drift away from the card lane that belongs to it. `cutout` is what a phone's
// notch or camera takes from the wider side: both side seats move in by it, so
// the table is the same on the left and the right.
export function responsiveTableLayout(width: number, height: number, cutout = 0): ResponsiveTableLayout {
  const shortLandscape = isShortLandscape(width, height);
  const shadowY = height <= SHORT_HEIGHT ? -0.25 : -0.4;
  const compact = width <= 700;

  if (shortLandscape) {
    const markerSize = width <= 700 ? 60 : 64;
    const sideSeatX = Math.max(markerSize / 2 + 18, cutout + markerSize / 2 + 4);
    const topSeatY = clamp(height * 0.2, 72, 88);
    const sideY = height * 0.52;
    // One trick in the middle of the table, and not a card beside each player far apart.
    const reach = clamp(width * 0.09, 62, 80);

    return {
      viewport: { width, height },
      opponentSeats: {
        1: { x: width - sideSeatX, y: sideY },
        2: { x: width / 2, y: topSeatY },
        3: { x: sideSeatX, y: sideY },
      },
      playedCards: {
        0: { x: width / 2, y: height * 0.633 },
        1: { x: width / 2 + reach, y: sideY },
        2: { x: width / 2, y: topSeatY + 105 },
        3: { x: width / 2 - reach, y: sideY },
      },
      handCenter: { x: width / 2, y: height * 0.825 },
      handWidthScale: clamp(width / 1100, 0.58, 0.78),
      handCardScale: 0.68,
      tableCardScale: 0.95,
      shadowY,
      markerSize,
    };
  }

  if (compact) {
    const markerSize = 66;
    const sideSeatX = markerSize / 2 + 19;
    const topSeatY = clamp(height * 0.16, 118, 150);
    const topCardY = topSeatY + 112;
    const sideY = clamp(height * 0.43, topSeatY + 155, height * 0.48);
    // Wide compact windows have taller cards, so the lanes keep clear of a seat's name.
    const sideCardInset = sideSeatX + markerSize / 2 + Math.max(40, width * 0.07);
    const handCenterY = height * 0.78;
    const bottomCardY = sideY + clamp(height * 0.11, 75, 102);
    // The camera comes closer as a window squares up, so the cards would take more of it. They give that back.
    const squaring = clamp((0.65 * height) / width, 0.7, 1);

    return {
      viewport: { width, height },
      opponentSeats: {
        1: { x: width - sideSeatX, y: sideY },
        2: { x: width / 2, y: topSeatY },
        3: { x: sideSeatX, y: sideY },
      },
      playedCards: {
        0: { x: width / 2, y: bottomCardY },
        1: { x: width - sideCardInset, y: sideY },
        2: { x: width / 2, y: topCardY },
        3: { x: sideCardInset, y: sideY },
      },
      handCenter: { x: width / 2, y: handCenterY },
      handWidthScale: clamp(width / 500, 0.7, 0.84) * squaring,
      handCardScale: (width <= 375 ? 1.08 : 1.12) * squaring,
      tableCardScale: 1.08 * squaring,
      shadowY,
      markerSize,
    };
  }

  const markerSize = 88;
  const sideSeatX = clamp(width * 0.12, 100, 220);
  const topSeatY = clamp(height * 0.14, 112, 138);
  const topCardY = topSeatY + 168;
  const short = height < 700;
  const sideY = short ? topCardY + 58 : Math.max(height * 0.46, topCardY + 70);
  // The cards grow with the window and the seats' names don't, so the lanes keep clear of a long name.
  const sideCardInset = sideSeatX + markerSize / 2 + Math.max(63, height * 0.075);
  // The fan's reach grows with the height, so it rises to stay off the status line under it.
  const handCenterY = short
    ? height - Math.max(105, height * 0.165)
    : height - clamp(height * 0.18, 110, 165);
  const bottomCardY = short ? sideY + 36 : sideY + clamp(height * 0.11, 68, 105);

  return {
    viewport: { width, height },
    opponentSeats: {
      1: { x: width - sideSeatX, y: sideY },
      2: { x: width / 2, y: topSeatY },
      3: { x: sideSeatX, y: sideY },
    },
    playedCards: {
      0: { x: width / 2, y: bottomCardY },
      1: { x: width - sideCardInset, y: sideY },
      2: { x: width / 2, y: topCardY },
      3: { x: sideCardInset, y: sideY },
    },
    handCenter: { x: width / 2, y: handCenterY },
    handWidthScale: clamp(width / 1024, 0.8, 1),
    handCardScale: short ? 0.86 : 1,
    tableCardScale: short ? 0.76 : 0.95,
    shadowY,
    markerSize,
  };
}

// Convert a CSS-pixel anchor into the Three.js table plane. The projected
// center of the resulting world point lands back on the exact screen anchor.
export function screenPointOnPlane(
  point: ScreenPoint,
  planeY: number,
  camera: THREE.PerspectiveCamera,
  viewport: { readonly width: number; readonly height: number }
): THREE.Vector3 {
  // This is called during boot, before the first renderer frame. Without an
  // explicit matrix update, unproject() can use the camera's constructor
  // transform and place a direct-loaded phone layout far above the viewport.
  camera.updateMatrixWorld(true);
  const ndc = new THREE.Vector3(
    (point.x / viewport.width) * 2 - 1,
    1 - (point.y / viewport.height) * 2,
    0.5
  );
  const direction = ndc.unproject(camera).sub(camera.position).normalize();
  const distance = (planeY - camera.position.y) / direction.y;
  return camera.position.clone().add(direction.multiplyScalar(distance));
}

// Project the actual vertices of every mesh instead of projecting a world
// axis-aligned Box3. The latter becomes inaccurate once a card is rotated in
// perspective and previously let real overlaps escape the browser tests.
export function objectScreenBounds(
  object: THREE.Object3D,
  camera: THREE.PerspectiveCamera,
  canvas: HTMLElement
) {
  camera.updateMatrixWorld(true);
  object.updateWorldMatrix(true, true);
  const projected: THREE.Vector3[] = [];

  object.traverse((child) => {
    if (!(child instanceof THREE.Mesh)) return;
    child.geometry.computeBoundingBox();
    const box = child.geometry.boundingBox;
    if (!box) return;
    for (const x of [box.min.x, box.max.x]) {
      for (const y of [box.min.y, box.max.y]) {
        for (const z of [box.min.z, box.max.z]) {
          projected.push(
            new THREE.Vector3(x, y, z)
              .applyMatrix4(child.matrixWorld)
              .project(camera)
          );
        }
      }
    }
  });

  const xs = projected.map((point) => ((point.x + 1) / 2) * canvas.clientWidth);
  const ys = projected.map((point) => ((1 - point.y) / 2) * canvas.clientHeight);
  return {
    left: Math.min(...xs),
    top: Math.min(...ys),
    right: Math.max(...xs),
    bottom: Math.max(...ys),
  };
}

type Point = { x: number; y: number };

// The outline a card covers on screen: the convex hull of its projected
// vertices. A tilted card's bounding box claims corners the card never
// reaches, so a test asking "is this text on a card?" uses this instead.
// With `shadow`, the outline is of the object's shadow instead: each vertex is
// carried along the light onto the plane that catches shadows.
export function objectScreenHull(
  object: THREE.Object3D,
  camera: THREE.PerspectiveCamera,
  canvas: HTMLElement,
  shadow?: { readonly light: THREE.Vector3; readonly planeY: number }
): Point[] {
  camera.updateMatrixWorld(true);
  object.updateWorldMatrix(true, true);
  const points: Point[] = [];
  object.traverse((child) => {
    if (!(child instanceof THREE.Mesh)) return;
    child.geometry.computeBoundingBox();
    const box = child.geometry.boundingBox;
    if (!box) return;
    for (const x of [box.min.x, box.max.x]) {
      for (const y of [box.min.y, box.max.y]) {
        for (const z of [box.min.z, box.max.z]) {
          const world = new THREE.Vector3(x, y, z).applyMatrix4(child.matrixWorld);
          if (shadow && shadow.light.y !== 0) {
            world.addScaledVector(shadow.light, (shadow.planeY - world.y) / shadow.light.y);
          }
          const point = world.project(camera);
          points.push({
            x: ((point.x + 1) / 2) * canvas.clientWidth,
            y: ((1 - point.y) / 2) * canvas.clientHeight,
          });
        }
      }
    }
  });
  if (points.length < 3) return points;
  // Andrew's monotone chain
  points.sort((a, b) => a.x - b.x || a.y - b.y);
  const cross = (o: Point, a: Point, b: Point) => (a.x - o.x) * (b.y - o.y) - (a.y - o.y) * (b.x - o.x);
  const half = (list: Point[]) => {
    const out: Point[] = [];
    for (const point of list) {
      while (out.length >= 2 && cross(out[out.length - 2], out[out.length - 1], point) <= 0) out.pop();
      out.push(point);
    }
    out.pop();
    return out;
  };
  return [...half(points), ...half([...points].reverse())];
}
