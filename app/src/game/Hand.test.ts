import * as THREE from "three";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { DragControls, type DragGate } from "../interaction/DragControls";
import { Card } from "./Card";
import { Hand } from "./Hand";

// The camera as SceneManager places it, for a phone upright, a phone on its side and a wide window.
const VIEWS = {
  "390x844": { width: 390, height: 844, position: [0, 6.83, 8.26], fov: 70, widthScale: 0.78, cardScale: 1.12 },
  "844x390": { width: 844, height: 390, position: [0, 5.9, 6.4], fov: 38, widthScale: 0.77, cardScale: 0.68 },
  "1280x800": { width: 1280, height: 800, position: [0, 5.9, 6.4], fov: 38, widthScale: 1, cardScale: 1 },
} as const;

describe.each(Object.entries(VIEWS))("the fan at %s", (_, view) => {
  const camera = new THREE.PerspectiveCamera(view.fov, view.width / view.height, 0.1, 100);
  const [x, y, z] = view.position;
  camera.position.set(x, y, z);
  camera.lookAt(0, 0.15, 0.1);
  camera.updateProjectionMatrix();
  camera.updateMatrixWorld(true);
  const listeners = new Map<string, (event: unknown) => void>();
  const mouse = (what: "down" | "move" | "up", clientX: number, clientY: number) =>
    listeners.get(`mouse${what}`)?.({ clientX, clientY, preventDefault: () => undefined });
  const canvas = {
    clientWidth: view.width,
    clientHeight: view.height,
    addEventListener: (type: string, listener: (event: unknown) => void) => listeners.set(type, listener),
    getBoundingClientRect: () => ({ left: 0, top: 0, width: view.width, height: view.height }),
  } as unknown as HTMLCanvasElement;
  let hand: Hand;
  let controls: DragControls;
  let mode: ReturnType<DragGate["mode"]>;

  const deal = (count: number) => {
    const scene = new THREE.Scene();
    hand = new Hand(scene, camera);
    hand.setWidthScale(view.widthScale);
    hand.setCardScale(view.cardScale);
    hand.setScreenCenter({ x: view.width / 2, y: view.height * 0.8 }, view);
    for (let index = 0; index < count; index++) {
      const card = new Card("heart", String(index), new THREE.Texture(), new THREE.Texture());
      card.mesh.userData.modelId = `card-${index}`;
      hand.addCard(card);
    }
    controls = new DragControls(camera, scene, canvas, hand, {
      mode: () => mode,
      canPlay: () => true,
      tryPlay: () => false,
      arrangementChanged: () => undefined,
    });
    hand.arrangeCards(null, true);
  };

  // At every point where cards overlap: the one drawn on top (the nearest) and the one a press there picks,
  // against the one that should be on top. `floating` is a card held above the rest.
  const wrongPoints = (floating: Card | null = null) => {
    const step = view.width / (floating ? 100 : 200);
    const cards = hand.getCards();
    cards.forEach((card) => card.mesh.updateMatrixWorld(true));
    const boxes = hand.cardScreenBounds(canvas);
    const wrong = { drawn: 0, picked: 0 };
    let overlaps = 0;
    const raycaster = new THREE.Raycaster();
    for (let x = Math.min(...boxes.map((box) => box.left)); x < Math.max(...boxes.map((box) => box.right)); x += step) {
      for (let y = Math.min(...boxes.map((box) => box.top)); y < Math.max(...boxes.map((box) => box.bottom)); y += step) {
        raycaster.setFromCamera(new THREE.Vector2((x / view.width) * 2 - 1, 1 - (y / view.height) * 2), camera);
        const hits = cards.flatMap((card) => {
          const hit = raycaster.intersectObject(card.mesh, true)[0];
          return hit ? [{ card, distance: hit.distance }] : [];
        });
        if (hits.length < 2) continue;
        overlaps++;
        const top = hits.find(({ card }) => card === floating) ?? hits[hits.length - 1];
        const nearest = hits.reduce((best, hit) => (hit.distance < best.distance ? hit : best));
        if (nearest.card !== top.card) wrong.drawn++;
        if (!floating && controls.cardAt(x, y) !== top.card) wrong.picked++;
      }
    }
    if (!floating) expect(overlaps).toBeGreaterThan(0);
    return wrong;
  };
  const NONE = { drawn: 0, picked: 0 };

  beforeEach(() => {
    vi.stubGlobal("window", {}); // no touch screen
    mode = "play";
    deal(8);
  });
  afterEach(() => vi.unstubAllGlobals());

  it.each([4, 5, 6, 7, 8])("lays each of %i cards on its left neighbour", (count) => {
    deal(count);
    expect(wrongPoints()).toEqual(NONE);
  });

  it("keeps them so while cards are raised", () => {
    const [, second, , fourth, , , seventh] = hand.getCards();
    hand.setLifted(["card-1", "card-4"], true);
    expect(wrongPoints()).toEqual(NONE);
    hand.setFocused("card-3", true);
    expect(wrongPoints()).toEqual(NONE);
    for (const card of [second, fourth, seventh]) {
      hand.setRaised([card]);
      hand.arrangeCards(null, true); // without waiting for it to rise
      expect(wrongPoints()).toEqual(NONE);
    }
  });

  it.each(["play", "arrange"] as const)("holds a card dragged to %s above the others", (what) => {
    mode = what;
    for (const card of [0, 3, 7].map((index) => hand.getCards()[index])) {
      const box = hand.cardScreenBounds(canvas)[hand.getCards().indexOf(card)];
      const [x, y] = [box.left + (box.right - box.left) * 0.4, (box.top + box.bottom) / 2];
      mouse("down", x, y);
      for (const across of [0.35, 0.5, 0.65]) {
        for (const height of [box.top + 5, y, box.bottom - 5]) {
          mouse("move", across * view.width, height);
          expect(wrongPoints(card).drawn).toBe(0);
          const held = hand.cardScreenBounds(canvas)[hand.getCards().indexOf(card)];
          expect((held.left + held.right) / 2 / view.width).toBeCloseTo(across, 1);
        }
      }
      mouse("up", x, y);
      hand.arrangeCards(null, true);
    }
  });
});
