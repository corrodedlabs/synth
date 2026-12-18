import * as THREE from "three";
import * as TWEEN from "@tweenjs/tween.js";
import { objectScreenBounds, screenPointOnPlane } from "./TableLayout";
import type { ResponsiveTableLayout, ScreenPoint, TableSeat } from "./TableLayout";

// The dealer's shuffle, cut and deal, shown before a hand's cards arrive.
// Presentation only: every card is face down and carries no identity, so
// nothing here can say which card went where. The server shuffles and deals.

const DECK_SIZE = 32;
const PACKET = 4;
const CARD_THICKNESS = 0.006;
const TABLE_Y = 0.2;
const HAND_Y = 0.3;
// Nominal timings (ms). A whole phase is stretched to the pacing profile.
const GATHER_SHOW = 140;
const GATHER_SLIDE = 220;
const GATHER_STACK = 260;
const SQUARE = 90;
const PICK_UP = 150;
const PACKET_GAP = 120;
const PACKET_FLIGHT = 230;
const CARD_STAGGER = 9;
const CUT_SLIDE = 240;
const CUT_OVER = 300;
const DEAL_STAGGER = 110;
const DEAL_FLIGHT = 320;
// How high things go: a held pile sits just off the table, a packet hops low.
const HELD = 0.07;
const HOP = 0.13;
// The leftover deck drops back in front of the dealer before the second round.
const REDEAL_DROP = 0.18;
// Screen pixels the cards keep from any name, line of text or button.
const KEEP_CLEAR = 6;

export interface ScreenRect {
  readonly left: number;
  readonly top: number;
  readonly right: number;
  readonly bottom: number;
}

// Play runs counter-clockwise and the player to the dealer's right speaks
// first, so the dealer sits just before the first bidder in turn order.
export function dealerSeat(firstBidder: TableSeat): TableSeat {
  return ((firstBidder + 3) % 4) as TableSeat;
}

// Packets go out one per seat, starting with the first bidder.
export function dealOrder(firstBidder: TableSeat): TableSeat[] {
  return [0, 1, 2, 3].map((step) => ((firstBidder + step) % 4) as TableSeat);
}

// Overhand packets: small runs lifted off the top, a few cards each.
export function overhandPackets(cards: number, random: () => number = Math.random): number[] {
  const packets: number[] = [];
  let left = cards;
  while (left > 0) {
    const size = Math.min(left, 3 + Math.floor(random() * 4));
    packets.push(size);
    left -= size;
  }
  return packets;
}

interface Move {
  start: number;
  end: number;
  readonly from: THREE.Vector3;
  readonly to: THREE.Vector3;
  readonly arc: number;
  readonly fromYaw: number;
  readonly toYaw: number;
  readonly fromScale: number;
  readonly toScale: number;
  // The card leaves the table once it lands (a dealt packet).
  readonly vanish: boolean;
}

interface Track {
  readonly mesh: THREE.Object3D;
  position: THREE.Vector3;
  yaw: number;
  scale: number;
  moves: Move[];
}

const ease = (t: number) => (t < 0.5 ? 2 * t * t : 1 - Math.pow(-2 * t + 2, 2) / 2);
const jitter = () => (Math.random() - 0.5) * 0.08;

export class DealerDeck {
  private readonly scene: THREE.Scene;
  private readonly camera: THREE.PerspectiveCamera;
  private readonly backMaterial: THREE.MeshStandardMaterial;
  private readonly meshes: THREE.Group[] = [];
  private layout: ResponsiveTableLayout | null = null;
  private tracks: Track[] = [];
  // Cards still in the dealer's stack, bottom first (indexes into tracks).
  private stack: number[] = [];
  private dealer: TableSeat = 0;
  private tween: TWEEN.Tween<{ t: number }> | null = null;
  // How far in from the dealer's trick lane the deck sits, chosen per deal.
  private inward = 0.8;
  // Shrinks the deck only when the full size would crowd a seat or HUD text.
  private deckFit = 1;
  // What the cards must never cover: seat names, the status line, the score.
  private keepOut: () => readonly ScreenRect[] = () => [];

  constructor(scene: THREE.Scene, camera: THREE.PerspectiveCamera, backTexture?: THREE.Texture) {
    // Face down both ways up, so a turning packet never shows a face.
    const geometry = new THREE.BoxGeometry(0.6, 0.9, 0.005);
    const edgeGeometry = new THREE.PlaneGeometry(0.6 * 1.035, 0.9 * 1.035);
    this.backMaterial = new THREE.MeshStandardMaterial({
      map: backTexture ?? null,
      color: backTexture ? 0xffffff : 0xf5f0e6,
      roughness: 1,
      metalness: 0,
    });
    const side = new THREE.MeshStandardMaterial({ color: 0xb8aea0, roughness: 1, metalness: 0 });
    // Warm darkened paper rim under each card (matching native/src/main.c draw_back_edge)
    // so a pile reads as a layered stack of cards rather than one flat sheet.
    const edgeMaterial = new THREE.MeshStandardMaterial({ color: 0x9e9283, roughness: 1, metalness: 0 });
    for (let index = 0; index < DECK_SIZE; index++) {
      const group = new THREE.Group();
      const card = new THREE.Mesh(geometry, [side, side, side, side, this.backMaterial, this.backMaterial]);
      card.castShadow = true;
      card.rotation.x = -Math.PI / 2;
      const edge = new THREE.Mesh(edgeGeometry, edgeMaterial);
      edge.rotation.x = -Math.PI / 2;
      edge.position.set(0, -0.003, 0.012);
      group.add(edge, card);
      group.rotation.order = "YXZ";
      group.userData.dealerDeck = true;
      this.meshes.push(group);
    }
    this.scene = scene;
    this.camera = camera;
  }

  public setBackTexture(texture: THREE.Texture) {
    this.backMaterial.map = texture;
    this.backMaterial.color.setHex(0xffffff);
    this.backMaterial.needsUpdate = true;
  }

  public setLayout(layout: ResponsiveTableLayout) {
    this.layout = layout;
  }

  public setKeepOut(keepOut: () => readonly ScreenRect[]) {
    this.keepOut = keepOut;
  }

  // Cards the dealer still holds: 16 during the auction (set aside, off the
  // table, so they can't sit under a prompt), none otherwise.
  public remaining(): number {
    return this.stack.length;
  }

  // Screen rectangles of every card still on the table, for layout tests.
  public screenBounds(canvas: HTMLElement) {
    return this.tracks
      .filter((track) => track.mesh.parent && track.mesh.visible)
      .map((track) => objectScreenBounds(track.mesh, this.camera, canvas));
  }

  public busy(): boolean {
    return this.tween !== null;
  }

  // Gather, two overhand shuffles, a cut, then the first round of packets.
  // The two piles sit side by side across the screen in front of the dealer.
  // The last hand's tricks gather into one deck and square up; the dealer
  // picks it up and drops small packets off its top onto the other side, a
  // couple in the air at once, then does it again back the other way; a cut,
  // a tap to square it, and the deal. Each card in a packet leaves a moment
  // after the one under it, so a packet reads as cards and not as a block.
  public shuffleAndDeal(firstBidder: TableSeat, shuffleMs: number, roundMs: number) {
    this.clear();
    if (!this.layout || shuffleMs + roundMs <= 0) return;
    this.dealer = dealerSeat(firstBidder);
    this.inward = this.chooseInward(this.dealer);
    const size = this.deckScale();
    this.tracks = this.meshes.map((mesh) => ({
      mesh,
      position: new THREE.Vector3(),
      yaw: 0,
      scale: size,
      moves: [],
    }));
    this.tracks.forEach((track) => this.scene.add(track.mesh));

    const left = this.anchor(this.dealer, -1);
    const middle = this.anchor(this.dealer, 0);
    const right = this.anchor(this.dealer, 1);
    let clock = 0;
    const shuffleMoves: Move[] = [];
    // A pile by hand is never quite square: each card sits a hair off.
    const mess = () => (Math.random() - 0.5) * 0.025 * size;
    const level = (base: THREE.Vector3, height: number, neat = false) =>
      base.clone().add(
        new THREE.Vector3(neat ? 0 : mess(), (height + 1) * CARD_THICKNESS, neat ? 0 : mess())
      );
    const move = (index: number, to: THREE.Vector3, start: number, end: number, arc = 0, yaw = jitter() * 0.6) => {
      const track = this.tracks[index];
      const last = track.moves[track.moves.length - 1];
      const entry: Move = {
        start,
        end,
        from: last ? last.to.clone() : track.position.clone(),
        to: to.clone(),
        arc,
        fromYaw: last ? last.toYaw : track.yaw,
        toYaw: yaw,
        fromScale: track.scale,
        toScale: track.scale,
        vanish: false,
      };
      track.moves.push(entry);
      shuffleMoves.push(entry);
    };
    const squareUp = (pile: number[], base: THREE.Vector3, lift = 0) =>
      pile.forEach((index, height) =>
        move(index, level(base, height, true).setY(base.y + lift + (height + 1) * CARD_THICKNESS), clock, clock + SQUARE, 0, 0)
      );

    // The last hand's tricks: one pile per team, either side of the dealer.
    const teamPiles = [this.tracks.slice(0, 16), this.tracks.slice(16)];
    teamPiles.forEach((pile, team) => {
      const base = team === 0 ? left : right;
      pile.forEach((track, height) => {
        track.position = level(base, height);
        track.yaw = jitter();
        track.mesh.visible = true;
      });
    });
    clock += GATHER_SHOW;
    // One slides to the middle, the other goes on top of it.
    teamPiles[0].forEach((track, height) =>
      move(this.tracks.indexOf(track), level(middle, height), clock, clock + GATHER_SLIDE)
    );
    teamPiles[1].forEach((track, height) =>
      move(
        this.tracks.indexOf(track),
        level(middle, 16 + height),
        clock + GATHER_SLIDE * 0.6 + height * 3,
        clock + GATHER_SLIDE * 0.6 + GATHER_STACK + height * 3,
        HOP * 1.4
      )
    );
    clock += GATHER_SLIDE * 0.6 + GATHER_STACK + 16 * 3;
    let stack = this.tracks.map((_, index) => index);
    squareUp(stack, middle);
    clock += SQUARE;

    // Two overhand shuffles, the second back the way the first came.
    const sides = [[left, right], [right, left]] as const;
    for (const [from, to] of sides) {
      // the dealer takes the deck up in one hand, just off the table
      stack.forEach((index, height) =>
        move(index, level(from, height, true).setY(from.y + HELD + (height + 1) * CARD_THICKNESS), clock, clock + PICK_UP, HOP * 0.5, 0)
      );
      clock += PICK_UP;
      const pile: number[] = [];
      for (const packetSize of overhandPackets(stack.length)) {
        const packet = stack.slice(stack.length - packetSize);
        stack = stack.slice(0, stack.length - packetSize);
        // the packet's bottom card leaves first, the ones above it just after
        packet.forEach((index, offset) => {
          const leave = clock + offset * CARD_STAGGER;
          move(index, level(to, pile.length + offset), leave, leave + PACKET_FLIGHT, HOP);
        });
        pile.push(...packet);
        clock += PACKET_GAP;
      }
      clock += PACKET_FLIGHT - PACKET_GAP + CARD_STAGGER * 6;
      stack = pile;
    }

    // The cut: the top half slides to the middle, and the rest goes over onto it.
    const half = stack.length / 2;
    const top = stack.slice(half);
    const bottom = stack.slice(0, half);
    top.forEach((index, height) => move(index, level(middle, height), clock, clock + CUT_SLIDE));
    clock += CUT_SLIDE * 0.7;
    bottom.forEach((index, height) => {
      const leave = clock + height * 2;
      move(index, level(middle, top.length + height), leave, leave + CUT_OVER, HOP * 1.6);
    });
    clock += CUT_OVER + bottom.length * 2;
    this.stack = [...top, ...bottom];
    // and a tap on the table to square it
    squareUp(this.stack, middle);
    clock += SQUARE;

    // Fit the nominal shuffle into the profile's time.
    const stretch = shuffleMs / clock;
    for (const entry of shuffleMoves) {
      entry.start *= stretch;
      entry.end *= stretch;
    }
    this.planRound(firstBidder, shuffleMs, roundMs);
    this.run(shuffleMs + roundMs);
  }

  // The second round of packets, from the deck left over from the first.
  // Returns false when there is no deck to deal from (a rejoin, say).
  public dealRound(firstBidder: TableSeat, roundMs: number): boolean {
    if (!this.layout || roundMs <= 0 || this.stack.length < PACKET * 4) {
      this.clear();
      return false;
    }
    this.stopTween();
    this.dealer = dealerSeat(firstBidder);
    this.inward = this.chooseInward(this.dealer);
    // the set-aside deck drops back in front of the dealer, then goes round
    const base = this.anchor(this.dealer, 0);
    const drop = roundMs * REDEAL_DROP;
    this.stack.forEach((index, height) => {
      const track = this.tracks[index];
      const rest = base.clone().setY(base.y + (height + 1) * CARD_THICKNESS);
      track.position = rest.clone().setY(rest.y + 0.3);
      track.yaw = jitter();
      track.scale = this.deckScale();
      track.moves = [{
        start: 0,
        end: drop,
        from: track.position.clone(),
        to: rest,
        arc: 0,
        fromYaw: track.yaw,
        toYaw: track.yaw,
        fromScale: track.scale,
        toScale: track.scale,
        vanish: false,
      }];
      this.scene.add(track.mesh);
    });
    this.planRound(firstBidder, drop, roundMs - drop);
    this.run(roundMs);
    return true;
  }

  // The real cards have arrived: dealt packets leave, and the leftover deck
  // (if any) is set aside until the second round, clear of the prompts.
  public finishRound() {
    // the round may have finished before the cards came: the leftover still goes
    if (this.tracks.length === 0) return;
    this.stopTween();
    this.tracks.forEach((track) => {
      const last = track.moves[track.moves.length - 1];
      if (last) this.apply(track, last.end);
      track.moves = [];
    });
    if (this.stack.length === 0) {
      this.clear();
      return;
    }
    this.stack.forEach((index) => this.scene.remove(this.tracks[index].mesh));
  }

  public clear() {
    this.stopTween();
    this.tracks.forEach((track) => this.scene.remove(track.mesh));
    this.tracks = [];
    this.stack = [];
  }

  private planRound(firstBidder: TableSeat, start: number, roundMs: number) {
    const stretch = roundMs / (DEAL_STAGGER * 3 + DEAL_FLIGHT);
    dealOrder(firstBidder).forEach((seat, order) => {
      const packet = this.stack.slice(this.stack.length - PACKET);
      this.stack = this.stack.slice(0, this.stack.length - PACKET);
      const begin = start + order * DEAL_STAGGER * stretch;
      const end = begin + DEAL_FLIGHT * stretch;
      const target = this.seatTarget(seat);
      packet.forEach((index, height) => {
        const track = this.tracks[index];
        const last = track.moves[track.moves.length - 1];
        const from = last ? last.to.clone() : track.position.clone();
        const fromYaw = last ? last.toYaw : track.yaw;
        // the four go out close together, not as one block
        const lag = (PACKET - 1 - height) * 14 * stretch;
        track.moves.push({
          start: begin + lag,
          end: end + lag,
          from,
          to: target.clone().setY(target.y + height * CARD_THICKNESS),
          arc: 0.45,
          fromYaw,
          toYaw: fromYaw + (seat % 2 === 1 ? Math.PI / 2 : 0),
          fromScale: track.scale,
          toScale: track.scale * (seat === 0 ? 1.1 : 0.45),
          vanish: true,
        });
      });
    });
  }

  private run(total: number) {
    this.stopTween();
    this.apply(null, 0);
    const clock = { t: 0 };
    this.tween = new TWEEN.Tween(clock)
      .to({ t: total }, total)
      .onUpdate(() => this.apply(null, clock.t))
      .onComplete(() => {
        this.tween = null;
        this.finishRound();
      })
      .start();
  }

  private stopTween() {
    this.tween?.stop();
    this.tween = null;
  }

  private apply(only: Track | null, time: number) {
    for (const track of only ? [only] : this.tracks) {
      const { mesh } = track;
      // a packet already dealt has left the table
      if (!mesh.parent) continue;
      let position = track.position;
      let yaw = track.yaw;
      let scale = track.scale;
      let visible = true;
      for (const entry of track.moves) {
        if (time < entry.start) break;
        const t = entry.end > entry.start ? Math.min(1, (time - entry.start) / (entry.end - entry.start)) : 1;
        const p = ease(t);
        position = entry.from.clone().lerp(entry.to, p);
        position.y += entry.arc * Math.sin(Math.PI * t);
        yaw = entry.fromYaw + (entry.toYaw - entry.fromYaw) * p;
        scale = entry.fromScale + (entry.toScale - entry.fromScale) * p;
        if (entry.vanish && t >= 1) visible = false;
      }
      mesh.position.copy(position);
      mesh.rotation.y = yaw;
      mesh.scale.setScalar(scale);
      mesh.visible = visible;
      if (!visible && mesh.parent) this.scene.remove(mesh);
    }
  }

  // The deck is the one thing on the table while it's shuffled: matches native/src/table.c DECK_SCALE.
  private deckScale() {
    return (this.layout?.tableCardScale ?? 1) * 1.45 * this.deckFit;
  }

  // In front of the dealer: their trick lane, drawn in towards the middle
  // of the table, then nudged to one side (-1) or the other (+1) for the
  // shuffle's two piles.
  private anchor(seat: TableSeat, side: -1 | 0 | 1, inward = this.inward): THREE.Vector3 {
    const layout = this.layout!;
    const lanes = layout.playedCards;
    const centre: ScreenPoint = {
      x: (lanes[0].x + lanes[1].x + lanes[2].x + lanes[3].x) / 4,
      y: (lanes[0].y + lanes[1].y + lanes[2].y + lanes[3].y) / 4,
    };
    const lane = lanes[seat];
    const spot: ScreenPoint = {
      x: lane.x + (centre.x - lane.x) * inward,
      y: lane.y + (centre.y - lane.y) * inward,
    };
    const world = screenPointOnPlane(spot, TABLE_Y, this.camera, layout.viewport);
    // The two piles sit side by side across the screen, whoever deals.
    return world.add(new THREE.Vector3(side * 0.4 * this.deckScale(), 0, 0));
  }

  // Nearest the middle of the table, at the largest size that keeps the whole
  // shuffle (both piles, the raised hand) off every name and line of text:
  // matches native/src/table.c choose_inward.
  private chooseInward(seat: TableSeat): number {
    const steps = [0.8, 0.65, 0.5, 0.35, 0.2];
    const fits = [1, 0.9, 0.8, 0.7];
    for (const fit of fits) {
      this.deckFit = fit;
      const half = this.deckScale() * 0.5;
      for (const inward of steps) {
        const points = ([-1, 0, 1] as const).map((side) => this.anchor(seat, side, inward));
        points.push(points[0].clone().setY(points[0].y + HELD + DECK_SIZE * CARD_THICKNESS));
        if (this.clearOfText(points, half * 0.6 * 1.15, half * 0.9 * 1.15)) return inward;
      }
    }
    return steps[steps.length - 1];
  }

  // Does a card of these half-extents (world x, z) at each point stay clear?
  private clearOfText(points: readonly THREE.Vector3[], halfX: number, halfZ: number): boolean {
    const layout = this.layout!;
    this.camera.updateMatrixWorld(true);
    const xs: number[] = [];
    const ys: number[] = [];
    for (const point of points) {
      for (const dx of [-halfX, halfX]) {
        for (const dz of [-halfZ, halfZ]) {
          const projected = point.clone().add(new THREE.Vector3(dx, 0, dz)).project(this.camera);
          xs.push(((projected.x + 1) / 2) * layout.viewport.width);
          ys.push(((1 - projected.y) / 2) * layout.viewport.height);
        }
      }
    }
    const left = Math.min(...xs) - KEEP_CLEAR;
    const right = Math.max(...xs) + KEEP_CLEAR;
    const top = Math.min(...ys) - KEEP_CLEAR;
    const bottom = Math.max(...ys) + KEEP_CLEAR;
    if (left < 0 || top < 0 || right > layout.viewport.width || bottom > layout.viewport.height) {
      return false;
    }
    return this.keepOut().every(
      (rect) => left >= rect.right || right <= rect.left || top >= rect.bottom || bottom <= rect.top
    );
  }

  // Where a packet lands: our own goes to the hand, an opponent's towards
  // their seat, stopping short of the name so the flight never covers it.
  private seatTarget(seat: TableSeat): THREE.Vector3 {
    const layout = this.layout!;
    // our own packet heads for the hand; an opponent's towards their seat
    const from = seat === 0 ? layout.handCenter : layout.playedCards[seat];
    const to = seat === 0 ? layout.playedCards[0] : layout.opponentSeats[seat];
    const reach = seat === 0 ? [0, 0.25, 0.5, 0.75, 1] : [0.5, 0.35, 0.2, 0, -0.15, -0.3];
    const planeY = seat === 0 ? HAND_Y : TABLE_Y;
    const size = this.deckScale() * (seat === 0 ? 1.1 : 0.45) * 1.15;
    // packets to the side seats turn a quarter on the way
    const [halfX, halfZ] = seat % 2 === 1 ? [0.45 * size, 0.3 * size] : [0.3 * size, 0.45 * size];
    let world = new THREE.Vector3();
    for (const t of reach) {
      const point: ScreenPoint = { x: from.x + (to.x - from.x) * t, y: from.y + (to.y - from.y) * t };
      world = screenPointOnPlane(point, planeY, this.camera, layout.viewport);
      // the end of the flight still carries some of its arc
      const stack = [world, world.clone().setY(world.y + 0.3)];
      if (this.clearOfText(stack, halfX, halfZ)) break;
    }
    return world;
  }
}
