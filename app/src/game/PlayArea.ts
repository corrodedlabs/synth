import * as THREE from 'three';
import * as TWEEN from '@tweenjs/tween.js';
import { Card } from './Card';
import { GamePacingProfile, gamePacing } from './GamePacing';
import { objectScreenBounds, screenPointOnPlane } from './TableLayout';
import type { ResponsiveTableLayout } from './TableLayout';

// How far a thrown card rises off the table at the top of its flight.
const ARC_HEIGHT = 0.7;
// Each seat's card lies a little askew, like cards tossed onto a table.
const TILTS = [0.05, -0.07, 0.04, 0.08];

export class PlayArea {
  private scene: THREE.Scene;
  private camera: THREE.PerspectiveCamera;
  private playedCards: Card[] = [];
  // Cards keep their own stable list while a trick is being resolved, so a
  // snapshot/leave can cancel the presentation without touching a later play.
  private resolvingCards: Card[] = [];
  private resolutionTween: TWEEN.Tween<{ progress: number }> | null = null;
  private resolutionId = 0;
  private pacing: GamePacingProfile = gamePacing();
  // Called as each thrown card touches down, for its sound.
  private onCardLand: (() => void) | null = null;
  private positions: THREE.Vector3[] = [
    new THREE.Vector3(),
    new THREE.Vector3(),
    new THREE.Vector3(),
    new THREE.Vector3(),
  ];

  constructor(scene: THREE.Scene, camera: THREE.PerspectiveCamera) {
    this.scene = scene;
    this.camera = camera;
  }

  public setViewportLayout(layout: ResponsiveTableLayout) {
    this.positions = ([0, 1, 2, 3] as const).map((playerIndex) =>
      screenPointOnPlane(
        layout.playedCards[playerIndex],
        0.2,
        this.camera,
        layout.viewport
      )
    );

    this.playedCards.forEach((card, index) => {
      const playerIndex = card.mesh.userData.playerIndex as number;
      this.placeCard(card, playerIndex, true, 0, index);
    });
  }

  // Keep anything already on the table in step when the viewport changes.
  public setCardScale(scale: number) {
    [...this.playedCards, ...this.resolvingCards].forEach((card) => {
      card.stopBounce();
      card.mesh.scale.setScalar(scale);
    });
  }

  public setOnCardLand(onCardLand: () => void) {
    this.onCardLand = onCardLand;
  }

  // Exact screen rectangles for cards currently in the trick. Browser tests
  // compare these with the fixed DOM seat markers to prevent layout overlap.
  public playedCardScreenBounds(canvas: HTMLElement) {
    return this.playedCards.map((card) => {
      this.camera.updateMatrixWorld(true);
      const center = card.mesh.getWorldPosition(new THREE.Vector3()).project(this.camera);
      return {
        player: card.mesh.userData.playerIndex as number,
        moving: card.isMoving(),
        centerX: ((center.x + 1) / 2) * canvas.clientWidth,
        centerY: ((1 - center.y) / 2) * canvas.clientHeight,
        ...objectScreenBounds(card.mesh, this.camera, canvas),
      };
    });
  }

  // Every card on the table, including a trick on its way to the winner.
  public tableCards(): Array<{ card: Card; player: number; collecting: boolean }> {
    return [
      ...this.playedCards.map((card) => ({ card, collecting: false })),
      ...this.resolvingCards.map((card) => ({ card, collecting: true })),
    ].map(({ card, collecting }) => ({
      card,
      player: card.mesh.userData.playerIndex as number,
      collecting,
    }));
  }

  public setPacing(pacing: GamePacingProfile) {
    this.pacing = pacing;
  }

  // Where each seat's card lies on screen once it has landed: the lanes that
  // text on the table keeps out of.
  public slotScreenBounds(canvas: HTMLElement, scale: number) {
    const outline = new THREE.Mesh(new THREE.BoxGeometry(0.6, 0.9, 0.005));
    const bounds = this.positions.map((position, playerIndex) => {
      const slot = new THREE.Group();
      slot.position.copy(position);
      slot.rotation.set(this.faceCameraRotX(position), 0, TILTS[playerIndex] ?? 0);
      slot.scale.setScalar(scale);
      slot.add(outline.clone());
      return objectScreenBounds(slot, this.camera, canvas);
    });
    outline.geometry.dispose();
    return bounds;
  }

  // `arc` is how high the throw rises: a card that starts close to its lane
  // barely needs to leave the table.
  public playCard(card: Card, playerIndex: number, arc = ARC_HEIGHT) {
    this.playedCards.push(card);
    card.mesh.userData.playerIndex = playerIndex;

    // If card was not in scene (e.g. from opponent), add it
    if (!card.mesh.parent) {
      this.scene.add(card.mesh);
    }

    const immediate = this.pacing.cardTravelMs === 0;
    this.placeCard(
      card,
      playerIndex,
      immediate,
      this.pacing.cardTravelMs,
      this.playedCards.length - 1,
      arc
    );
  }

  private placeCard(
    card: Card,
    playerIndex: number,
    immediate: boolean,
    duration: number,
    stackIndex: number,
    arc = ARC_HEIGHT
  ) {
    const pos = this.positions[playerIndex];
    const y = pos.y + ((stackIndex + 1) * 0.005);
    if (immediate) {
      card.stopBounce();
      card.setPosition(pos.x, y, pos.z, true);
    } else {
      card.arcTo(pos.x, y, pos.z, duration, arc, () => {
        card.landingBounce(this.pacing.cardLandMs);
        this.onCardLand?.();
      });
    }

    // Face the camera head-on so ranks stay readable, with a slight
    // per-seat tilt so the trick reads like cards tossed onto a table.
    card.setRotation(this.faceCameraRotX(pos), 0, TILTS[playerIndex] ?? 0, immediate, duration);
  }

  private faceCameraRotX(position: THREE.Vector3): number {
    const toCamera = this.camera.position.clone().sub(position);
    return -Math.atan2(toCamera.y, toCamera.z);
  }

  // Resolves one completed trick as a presentation sequence: identify the
  // winner first, then collect the packet. The server still decides every
  // card, winner, and score; this only gives the table time to read it.
  public resolveTrick(
    winnerIndex: number | null,
    callbacks: { onCollect: () => void; onComplete: () => void }
  ) {
    if (winnerIndex === null || this.playedCards.length === 0) {
      this.clearTable();
      callbacks.onComplete();
      return;
    }

    this.cancelResolution(true);
    const cards = this.playedCards;
    this.playedCards = [];
    this.resolvingCards = cards;
    const resolution = ++this.resolutionId;
    const winningCard = cards.find((card) => card.mesh.userData.playerIndex === winnerIndex);
    winningCard?.setTrickWinner(true, this.pacing.reducedMotion ? 0 : 180);

    const reveal = new TWEEN.Tween({ progress: 0 })
      .to({ progress: 1 }, this.pacing.winnerRevealMs)
      .easing(TWEEN.Easing.Quadratic.Out)
      .onComplete(() => {
        if (resolution !== this.resolutionId) return;
        callbacks.onCollect();
        this.collectTrick(cards, winnerIndex, resolution, callbacks.onComplete);
      })
      .start();
    this.resolutionTween = reveal;
  }

  // Immediately removes cards. This is deliberately separate from
  // resolveTrick for resets, reconnect snapshots, and a defensive clear.
  public clearTable() {
    const cards = [...this.playedCards, ...this.resolvingCards];
    this.playedCards = [];
    this.cancelResolution(false);
    this.resolvingCards = [];
    cards.forEach((card) => {
      card.cancelPresentation();
      this.scene.remove(card.mesh);
    });
  }

  private collectTrick(
    cards: Card[],
    winnerIndex: number,
    resolution: number,
    onComplete: () => void
  ) {
    // The winner gathers the trick onto their own card and it sinks into the
    // table there. Sweeping it off towards the winner's seat ran the cards
    // over the seats' names and the trick's outcome on the way.
    const target = this.positions[winnerIndex];
    let remaining = cards.length;
    cards.forEach((card) => {
      card.setTrickWinner(false, 0);
      const baseScale = card.mesh.scale.x;
      card.setPosition(
        target.x,
        target.y + 0.02,
        target.z,
        this.pacing.cardCollectMs === 0,
        this.pacing.cardCollectMs * 0.6
      );
      // The position tween belongs to Card so incoming resets can cancel it.
      // A small companion tween shrinks the gathered packet away and gives all
      // cards one collection completion.
      new TWEEN.Tween({ progress: 0 })
        .to({ progress: 1 }, this.pacing.cardCollectMs)
        .easing(TWEEN.Easing.Quadratic.In)
        .onUpdate(({ progress }) => {
          if (resolution !== this.resolutionId) return;
          card.mesh.scale.setScalar(baseScale * (1 - 0.9 * progress));
        })
        .onComplete(() => {
          if (resolution !== this.resolutionId) return;
          card.cancelPresentation();
          this.scene.remove(card.mesh);
          remaining--;
          if (remaining === 0) {
            this.resolvingCards = [];
            this.resolutionTween = null;
            onComplete();
          }
        })
        .start();
    });
  }

  private cancelResolution(removeCards: boolean) {
    this.resolutionId++;
    this.resolutionTween?.stop();
    this.resolutionTween = null;
    if (removeCards) {
      this.resolvingCards.forEach((card) => {
        card.cancelPresentation();
        this.scene.remove(card.mesh);
      });
      this.resolvingCards = [];
    }
  }
}
