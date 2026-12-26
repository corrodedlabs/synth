import * as THREE from 'three';
import { Card } from './Card';
import { CARD_GEOMETRY } from './CardShape';
import { objectScreenBounds, objectScreenHull, screenPointOnPlane } from './TableLayout';
import type { ScreenPoint } from './TableLayout';

// World units a playable card rises by, at card scale 1 (a card is 0.9 tall).
const LIFT = 0.12;
// And the one the player is on, by mouse, touch or keyboard, rises by this much again.
const RAISE = 0.1;
// One being moved along the fan.
const FLOAT = 0.24;
// The cards lie in layers, like sheets of paper facing the eye, each this far in front of the one to its left.
const LAYER = 0.012;

export class Hand {
  private cards: Card[] = [];
  private scene: THREE.Scene;
  private camera: THREE.PerspectiveCamera;
  private handCenter = new THREE.Vector3(0, 0.3, 2.0);
  // Narrow screens compress the fan (more overlap) so it stays in frame.
  private widthScale = 1;
  // Phones blow the cards up a little so ranks stay thumb-readable.
  private cardScale = 1;
  private dealTimers = new Set<number>();
  // Cards standing proud of the fan: the ones that can be played right now.
  private liftedIds: ReadonlySet<string> = new Set();
  private focusedId: string | null = null;
  // Standing higher than the rest: the card under the mouse, and one tapped once.
  private raised: ReadonlySet<Card> = new Set();
  private onChange: () => void = () => undefined;

  // Told whenever a card comes, goes or changes places.
  public setOnChange(onChange: () => void) {
    this.onChange = onChange;
  }

  // Marks the card the keyboard is on.
  public setFocused(id: string | null, immediate: boolean) {
    if (id === this.focusedId) return;
    this.focusedId = id;
    this.arrangeCards(null, immediate, 140);
  }

  public setWidthScale(scale: number) {
    if (scale === this.widthScale) return;
    this.widthScale = scale;
    this.arrangeCards();
  }

  public setCardScale(scale: number) {
    if (scale === this.cardScale) return;
    this.cardScale = scale;
    this.cards.forEach((card) => card.mesh.scale.setScalar(scale));
  }

  public setScreenCenter(
    center: ScreenPoint,
    viewport: { readonly width: number; readonly height: number }
  ) {
    const world = screenPointOnPlane(center, this.handCenter.y, this.camera, viewport);
    if (world.x === this.handCenter.x && world.z === this.handCenter.z) return;
    this.handCenter.x = world.x;
    this.handCenter.z = world.z;
    this.arrangeCards();
  }

  constructor(scene: THREE.Scene, camera: THREE.PerspectiveCamera) {
    this.scene = scene;
    this.camera = camera;
  }

  // Tilt that points a card's face straight at the camera from a position
  private faceCameraRotX(position: THREE.Vector3): number {
    const toCamera = this.camera.position.clone().sub(position);
    return -Math.atan2(toCamera.y, toCamera.z);
  }

  public addCard(card: Card) {
    this.cards.push(card);
    card.mesh.scale.setScalar(this.cardScale);
    card.mesh.traverse((obj) => {
      if (obj instanceof THREE.Mesh) {
        obj.castShadow = true;
      }
    });
    // Spawn face-toward-camera just below the fan so dealt cards slide in
    // instead of flashing their backs while the rotation tween catches up,
    // and from close enough that they never cross the status line below.
    const spawn = new THREE.Vector3(this.handCenter.x, this.handCenter.y - 0.2, this.handCenter.z + 0.1);
    card.setPosition(spawn.x, spawn.y, spawn.z, true);
    card.setRotation(this.faceCameraRotX(spawn), 0, 0, true);
    this.scene.add(card.mesh);
    this.arrangeCards();
    this.onChange();
  }

  // The server already sends four cards before the auction and four after
  // trump selection. Staggering each packet gives the hand a clear deal
  // rhythm without delaying the authoritative hand model.
  public dealCards(
    cards: readonly Card[],
    staggerMs: number,
    onComplete?: () => void,
    completeMs = staggerMs * Math.max(0, cards.length - 1) + 400
  ) {
    this.cancelPendingDeals();
    cards.forEach((card, index) => {
      const delay = staggerMs * index;
      if (delay === 0) {
        this.addCard(card);
        return;
      }
      const timer = window.setTimeout(() => {
        this.dealTimers.delete(timer);
        this.addCard(card);
      }, delay);
      this.dealTimers.add(timer);
    });
    if (onComplete) {
      if (completeMs <= 0) {
        onComplete();
      } else {
        const timer = window.setTimeout(() => {
          this.dealTimers.delete(timer);
          onComplete();
        }, completeMs);
        this.dealTimers.add(timer);
      }
    }
  }

  public cancelPendingDeals() {
    this.dealTimers.forEach((timer) => window.clearTimeout(timer));
    this.dealTimers.clear();
  }

  // Lift is part of a card's fan slot, so hovering, arming and dropping a card
  // all come back to the same place. Purely visual: the rules live elsewhere.
  public setLifted(ids: readonly string[], immediate = false) {
    const next = new Set(ids);
    if (next.size === this.liftedIds.size && ids.every((id) => this.liftedIds.has(id))) return;
    this.liftedIds = next;
    this.arrangeCards(null, immediate, 220);
  }

  public setRaised(cards: readonly Card[]) {
    if (cards.length === this.raised.size && cards.every((card) => this.raised.has(card))) return;
    this.raised = new Set(cards);
    this.arrangeCards(null, false, 200);
  }

  public removeCard(card: Card) {
    const index = this.cards.indexOf(card);
    if (index > -1) {
      this.cards.splice(index, 1);
      card.setFocused(false);
      this.arrangeCards();
      this.onChange();
    }
  }

  // Visual order is deliberately owned by Hand, not GameModel: arranging a
  // hand is private presentation and must never alter authoritative cards.
  public orderIds(): string[] {
    return this.cards.map((card) => (card.mesh.userData.modelId as string) ?? "");
  }

  public setOrder(cardIds: readonly string[]) {
    const byId = new Map(
      this.cards.map((card) => [(card.mesh.userData.modelId as string) ?? "", card])
    );
    const ordered: Card[] = [];
    const seen = new Set<Card>();
    for (const id of cardIds) {
      const card = byId.get(id);
      if (card && !seen.has(card)) {
        ordered.push(card);
        seen.add(card);
      }
    }
    for (const card of this.cards) {
      if (!seen.has(card)) ordered.push(card);
    }
    this.cards = ordered;
    this.arrangeCards();
    this.onChange();
  }

  // Move one card while leaving it under the pointer. Neighbours animate to
  // their new fan slots and the floating card settles on pointer-up.
  public moveCard(card: Card, targetIndex: number): boolean {
    const currentIndex = this.cards.indexOf(card);
    if (currentIndex < 0) return false;
    const clamped = Math.max(0, Math.min(this.cards.length - 1, targetIndex));
    if (currentIndex === clamped) return false;
    this.cards.splice(currentIndex, 1);
    this.cards.splice(clamped, 0, card);
    this.arrangeCards(card);
    this.onChange();
    return true;
  }

  public closestSlotIndex(clientX: number, canvas: HTMLElement): number {
    if (this.cards.length === 0) return 0;
    const rect = canvas.getBoundingClientRect();
    let closestIndex = 0;
    let closestDistance = Number.POSITIVE_INFINITY;
    for (let index = 0; index < this.cards.length; index += 1) {
      const projected = this.computeLayout(index, this.cards.length).position.clone().project(this.camera);
      const slotX = rect.left + ((projected.x + 1) / 2) * rect.width;
      const distance = Math.abs(clientX - slotX);
      if (distance < closestDistance) {
        closestDistance = distance;
        closestIndex = index;
      }
    }
    return closestIndex;
  }

  // Canonical fan slot for a card index in a hand of `count` cards.
  // Fan with near-full card visibility: spacing adapts to hand size so
  // every rank stays readable (cards are 0.6 wide; leave ~0.07 overlap).
  private computeLayout(index: number, count: number): { position: THREE.Vector3; rotation: THREE.Euler } {
    const layout = this.fanSlot(index, count);
    const card = this.cards[index];
    const id = card?.mesh.userData.modelId as string | undefined;
    if (id !== undefined && this.liftedIds.has(id)) this.rise(layout, LIFT);
    return layout;
  }

  // Straight up the screen, within the card's own layer: a tilted card rising along its own axis would
  // slide under its neighbour, right where the player is about to tap it.
  private rise(slot: { position: THREE.Vector3; rotation: THREE.Euler }, by: number) {
    slot.position.addScaledVector(
      new THREE.Vector3(0, 1, 0).applyEuler(new THREE.Euler(slot.rotation.x, 0, 0)),
      by * this.cardScale
    );
  }

  private fanSlot(index: number, count: number): { position: THREE.Vector3; rotation: THREE.Euler } {
    const step = 0.53 * this.widthScale;
    const spreadX = Math.min((step * (count - 1)) / 2, 2.4 * this.widthScale);
    const curveHeight = 0.4; // gentle arc

    const p0 = new THREE.Vector2(-spreadX, this.handCenter.y);
    const p1 = new THREE.Vector2(0, this.handCenter.y + curveHeight);
    const p2 = new THREE.Vector2(spreadX, this.handCenter.y);

    const t = count > 1 ? index / (count - 1) : 0.5;

    // Quadratic bezier position
    const oneMinusT = 1 - t;
    const x = oneMinusT * oneMinusT * p0.x + 2 * oneMinusT * t * p1.x + t * t * p2.x;
    const y = oneMinusT * oneMinusT * p0.y + 2 * oneMinusT * t * p1.y + t * t * p2.y;

    // Gentle rotation for elegant fan; every card has the one tilt towards the
    // camera, so ranks are never foreshortened and no two cards cut into each other.
    const normalizedPos = (t - 0.5) * 2; // -1 to 1
    const maxRotation = 0.16; // ~9 degrees max keeps neighbours readable
    const rotX = this.faceCameraRotX(this.handCenter);
    const rotation = new THREE.Euler(rotX, 0, -normalizedPos * maxRotation);

    // The arc bends towards the camera as it rises, which would lay the middle
    // cards on top. So each goes to its layer along the line it is seen on: the
    // same place on screen, over its left neighbour and under its right one.
    const position = new THREE.Vector3(x, y, this.handCenter.z);
    const towardsEye = new THREE.Vector3(0, 0, 1).applyEuler(new THREE.Euler(rotX, 0, 0));
    const layer = new THREE.Plane().setFromNormalAndCoplanarPoint(
      towardsEye,
      this.handCenter.clone().addScaledVector(towardsEye, index * LAYER)
    );
    const sight = new THREE.Ray(this.camera.position, position.clone().sub(this.camera.position).normalize());
    sight.intersectPlane(layer, position);
    return { position, rotation };
  }

  // A card being moved to another place in the fan: under the pointer, a little above its slot and over all
  // the others.
  public floatAt(card: Card, clientX: number, canvas: HTMLElement) {
    const { position, rotation } = this.computeLayout(this.cards.indexOf(card), this.cards.length);
    this.rise({ position, rotation }, FLOAT);
    const towardsEye = new THREE.Vector3(0, 0, 1).applyEuler(new THREE.Euler(rotation.x, 0, 0));
    position.addScaledVector(towardsEye, this.cards.length * LAYER);
    const rect = canvas.getBoundingClientRect();
    position.project(this.camera).setX(((clientX - rect.left) / rect.width) * 2 - 1).unproject(this.camera);
    card.setPosition(position.x, position.y, position.z, true);
    card.setRotation(rotation.x, rotation.y, rotation.z, true);
  }

  // A card's slot, higher while the player is on it.
  private placeOf(index: number): { position: THREE.Vector3; rotation: THREE.Euler } {
    const layout = this.computeLayout(index, this.cards.length);
    const card = this.cards[index];
    if (this.raised.has(card) || this.isFocused(card)) this.rise(layout, RAISE);
    return layout;
  }

  private isFocused(card: Card): boolean {
    return this.focusedId !== null && card.mesh.userData.modelId === this.focusedId;
  }

  public arrangeCards(floatingCard: Card | null = null, immediate = false, duration = 400) {
    this.cards.forEach((card, index) => {
      const layout = this.placeOf(index);
      card.setFocused(this.isFocused(card));
      if (card === floatingCard) return;
      card.setPosition(layout.position.x, layout.position.y, layout.position.z, immediate, duration);
      card.setRotation(layout.rotation.x, layout.rotation.y, layout.rotation.z, immediate, duration);
    });
  }

  public getCards(): Card[] {
    return this.cards;
  }

  public cardScreenBounds(canvas: HTMLElement) {
    return this.cards.map((card) => ({
      id: (card.mesh.userData.modelId as string) ?? "",
      ...objectScreenBounds(card.mesh, this.camera, canvas),
    }));
  }

  // The screen band a full fan of `count` cards takes, with every card in its
  // slot: from the top of a raised card down to the foot of the fan's shadow
  // (a band on the table that reads as part of the hand). Text keeps out of it.
  public fanScreenExtent(
    canvas: HTMLElement,
    count: number,
    shadow?: { readonly light: THREE.Vector3; readonly planeY: number }
  ): { top: number; bottom: number; left: number; right: number } {
    let top = Infinity;
    let bottom = -Infinity;
    let left = Infinity;
    let right = -Infinity;
    for (let index = 0; index < count; index++) {
      const layout = this.fanSlot(index, count);
      const slot = this.cardIn(layout);
      const resting = objectScreenBounds(slot, this.camera, canvas);
      bottom = Math.max(bottom, resting.bottom);
      left = Math.min(left, resting.left);
      right = Math.max(right, resting.right);
      if (shadow) {
        for (const point of objectScreenHull(slot, this.camera, canvas, shadow)) {
          bottom = Math.max(bottom, point.y);
        }
      }
      this.rise(layout, LIFT);
      slot.position.copy(layout.position);
      top = Math.min(top, objectScreenBounds(slot, this.camera, canvas).top);
    }
    return { top, bottom, left, right };
  }

  // The highest a raised card gets, however many are left in the hand.
  public raisedTop(canvas: HTMLElement): number {
    let top = Infinity;
    for (let count = 1; count <= 8; count++) {
      for (let index = 0; index < count; index++) {
        const layout = this.fanSlot(index, count);
        this.rise(layout, LIFT + RAISE);
        top = Math.min(top, objectScreenBounds(this.cardIn(layout), this.camera, canvas).top);
      }
    }
    return top;
  }

  private cardIn({ position, rotation }: { position: THREE.Vector3; rotation: THREE.Euler }): THREE.Mesh {
    const card = new THREE.Mesh(CARD_GEOMETRY);
    card.position.copy(position);
    card.rotation.copy(rotation);
    card.scale.setScalar(this.cardScale);
    return card;
  }

  // Whether this points at the place a card has in the fan when nothing raises it.
  public pointsAtSlot(raycaster: THREE.Raycaster, card: Card): boolean {
    const index = this.cards.indexOf(card);
    if (index < 0) return false;
    const slot = this.cardIn(this.computeLayout(index, this.cards.length));
    slot.updateMatrixWorld();
    return raycaster.intersectObject(slot).length > 0;
  }

  // Where each card's slot is on screen, by the card's id.
  public slotScreenBounds(canvas: HTMLElement) {
    return new Map(
      this.cards.map((card, index) => {
        const slot = this.cardIn(this.computeLayout(index, this.cards.length));
        return [(card.mesh.userData.modelId as string) ?? "", objectScreenBounds(slot, this.camera, canvas)] as const;
      })
    );
  }

  // Where the top of the fan is on screen with every card in its slot, whether or not it has got there yet.
  public fanScreenTop(canvas: HTMLElement): number | null {
    if (this.cards.length === 0) return null;
    return Math.min(
      ...this.cards.map((card, index) => {
        const { position, rotation } = this.computeLayout(index, this.cards.length);
        const slot = new THREE.Group();
        slot.position.copy(position);
        slot.rotation.copy(rotation);
        slot.scale.setScalar(this.cardScale);
        slot.add(...card.mesh.children.map((child) => child.clone()));
        return objectScreenBounds(slot, this.camera, canvas).top;
      })
    );
  }
}
