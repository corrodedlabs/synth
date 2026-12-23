import * as THREE from 'three';
import * as TWEEN from '@tweenjs/tween.js';
import { CARD_GEOMETRY, CARD_HEIGHT, CARD_OUTLINE, CARD_WIDTH } from './CardShape';

const SIDE = new THREE.Color(0xf5f0e6);
// Shades laid over a card's own colours. The dimming is the Android table's
// (draw_card in native/src/main.c), and like it, in linear light.
const PLAIN = new THREE.Color(1, 1, 1);
const DIMMED = new THREE.Color(0.62, 0.62, 0.62 * 0.95);
// The winner of a trick keeps its colours. It grows as on Android, and a thin
// gold rim shows from behind it.
const WINNER_SCALE = 1.08;
const WINNER_RIM = new THREE.MeshBasicMaterial({ color: 0xc99a3c });
const RIM_WIDTH = 0.011;
// The card the keyboard is on has the same thin rim, in the red that marks a focused button.
const FOCUS_RIM = new THREE.MeshBasicMaterial({ color: 0xa33c2e });
const FOCUS_RIM_WIDTH = 0.016;

export class Card {
  public mesh: THREE.Group;
  public suit: string;
  public rank: string;
  public isSelected: boolean = false;
  public isDraggable: boolean = true;

  private frontMaterial: THREE.MeshBasicMaterial;
  private backMaterial: THREE.MeshBasicMaterial;
  private sideMaterial: THREE.MeshBasicMaterial;
  private dimmed = false;
  private rim: THREE.Mesh | null = null;
  private focusRim: THREE.Mesh | null = null;
  private positionTween: TWEEN.Tween<THREE.Vector3> | TWEEN.Tween<{ progress: number }> | null = null;
  private bounceTween: TWEEN.Tween<{ progress: number }> | null = null;
  private bounceBaseScale = 1;
  private rotationTween: TWEEN.Tween<THREE.Euler> | null = null;
  private winnerTween: TWEEN.Tween<THREE.Vector3> | null = null;
  private winnerBaseScale: THREE.Vector3 | null = null;

  constructor(suit: string, rank: string, frontTexture: THREE.Texture, backTexture: THREE.Texture) {
    this.suit = suit;
    this.rank = rank;
    this.mesh = new THREE.Group();

    // Unlit, so a card on the table has the colours it was painted in, the same
    // as on the home and result screens. Its shadow on the table gives the depth.
    this.frontMaterial = new THREE.MeshBasicMaterial({ map: frontTexture });
    this.backMaterial = new THREE.MeshBasicMaterial({ map: backTexture });

    // Cream colored sides to match zen style
    this.sideMaterial = new THREE.MeshBasicMaterial({ color: SIDE });

    const mesh = new THREE.Mesh(CARD_GEOMETRY, [this.sideMaterial, this.frontMaterial, this.backMaterial]);

    // Enable shadow casting for floating card effect
    mesh.castShadow = true;
    mesh.receiveShadow = false; // Cards don't receive shadows on themselves
    
    this.mesh.add(mesh);
    this.mesh.userData = { card: this }; // Link back to Card instance
  }

  // True while the card is travelling, bouncing or turning. Tests measure cards only once it's false.
  public isMoving(): boolean {
    return this.positionTween !== null || this.bounceTween !== null || this.rotationTween !== null;
  }

  public setPosition(x: number, y: number, z: number, immediate = false, duration = 500) {
    // Cancel any in-flight tween so stale targets can't drag the card back
    if (this.positionTween) {
      this.positionTween.stop();
      this.positionTween = null;
    }
    if (immediate) {
      this.mesh.position.set(x, y, z);
    } else {
      this.positionTween = new TWEEN.Tween(this.mesh.position)
        .to({ x, y, z }, duration)
        .easing(TWEEN.Easing.Quadratic.Out)
        .onComplete(() => {
          this.positionTween = null;
        })
        .start();
    }
  }

  // A throw: the card rises off the table on its way across and comes down
  // onto the target. Stopping it (any later setPosition) simply leaves the card
  // to its new orders, so onLand only fires for a card that really landed.
  public arcTo(
    x: number,
    y: number,
    z: number,
    duration: number,
    height: number,
    onLand?: () => void
  ) {
    this.positionTween?.stop();
    const from = this.mesh.position.clone();
    const to = new THREE.Vector3(x, y, z);
    this.positionTween = new TWEEN.Tween({ progress: 0 })
      .to({ progress: 1 }, duration)
      .easing(TWEEN.Easing.Cubic.Out)
      .onUpdate(({ progress }) => {
        this.mesh.position.lerpVectors(from, to, progress);
        this.mesh.position.y += height * 4 * progress * (1 - progress);
      })
      .onComplete(() => {
        this.positionTween = null;
        this.mesh.position.copy(to);
        onLand?.();
      })
      .start();
  }

  // The small squash a card makes as it lands. Always ends back at the scale
  // it started from, including when it is stopped early.
  public landingBounce(duration: number) {
    this.stopBounce();
    if (duration <= 0) return;
    this.bounceBaseScale = this.mesh.scale.x;
    this.bounceTween = new TWEEN.Tween({ progress: 0 })
      .to({ progress: 1 }, duration)
      .onUpdate(({ progress }) => {
        const squash =
          progress < 0.4
            ? 1 + 0.07 * (progress / 0.4)
            : progress < 0.75
              ? 1.07 - 0.1 * ((progress - 0.4) / 0.35)
              : 0.97 + 0.03 * ((progress - 0.75) / 0.25);
        this.mesh.scale.setScalar(this.bounceBaseScale * squash);
      })
      .onComplete(() => {
        this.bounceTween = null;
        this.mesh.scale.setScalar(this.bounceBaseScale);
      })
      .start();
  }

  public stopBounce() {
    if (!this.bounceTween) return;
    this.bounceTween.stop();
    this.bounceTween = null;
    this.mesh.scale.setScalar(this.bounceBaseScale);
  }

  public setRotation(x: number, y: number, z: number, immediate = false, duration = 500) {
    if (this.rotationTween) {
      this.rotationTween.stop();
      this.rotationTween = null;
    }
    if (immediate) {
      this.mesh.rotation.set(x, y, z);
    } else {
      this.rotationTween = new TWEEN.Tween(this.mesh.rotation)
        .to({ x, y, z }, duration)
        .easing(TWEEN.Easing.Quadratic.Out)
        .onComplete(() => {
          this.rotationTween = null;
        })
        .start();
    }
  }

  public highlight(active: boolean) {
    if (active) {
      this.mesh.position.y += 0.15; // Subtle lift
    } else {
      this.mesh.position.y -= 0.15;
    }
  }

  // Unplayable cards fade into the felt while the table waits on us.
  public setDimmed(dimmed: boolean) {
    if (this.dimmed === dimmed) return;
    this.dimmed = dimmed;
    this.tint();
  }

  // The material color multiplies the painted face.
  private tint() {
    const shade = this.dimmed ? DIMMED : PLAIN;
    this.frontMaterial.color.copy(shade);
    this.backMaterial.color.copy(shade);
    this.sideMaterial.color.copy(SIDE).multiply(shade);
  }

  public isDimmed(): boolean {
    return this.dimmed;
  }

  // The winning card needs a brief, readable identity before its trick is
  // collected: a gold rim, and a size larger. That works with every suit and
  // does not cover a rank or depend on a color-only signal.
  public setTrickWinner(active: boolean, duration = 180) {
    this.stopBounce(); // the winner's scale must be measured from the true size
    if (this.winnerTween) {
      this.winnerTween.stop();
      this.winnerTween = null;
    }

    this.showRim(active);

    if (active) {
      this.winnerBaseScale = this.mesh.scale.clone();
      const target = this.winnerBaseScale.clone().multiplyScalar(WINNER_SCALE);
      if (duration === 0) {
        this.mesh.scale.copy(target);
        return;
      }
      this.winnerTween = new TWEEN.Tween(this.mesh.scale)
        .to({ x: target.x, y: target.y, z: target.z }, duration)
        .easing(TWEEN.Easing.Back.Out)
        .onComplete(() => {
          this.winnerTween = null;
        })
        .start();
      return;
    }

    const target = this.winnerBaseScale;
    this.winnerBaseScale = null;
    if (target === null) return;
    if (duration === 0) {
      this.mesh.scale.copy(target);
      return;
    }
    this.winnerTween = new TWEEN.Tween(this.mesh.scale)
      .to({ x: target.x, y: target.y, z: target.z }, duration)
      .easing(TWEEN.Easing.Quadratic.Out)
      .onComplete(() => {
        this.winnerTween = null;
      })
      .start();
  }

  private showRim(shown: boolean) {
    this.rim?.removeFromParent();
    this.rim = null;
    if (!shown) return;
    this.rim = this.addRim(WINNER_RIM, RIM_WIDTH);
  }

  private addRim(material: THREE.Material, width: number): THREE.Mesh {
    const rim = new THREE.Mesh(CARD_OUTLINE, material);
    rim.position.z = -0.004; // behind the card's back
    rim.scale.set(1 + (width * 2) / CARD_WIDTH, 1 + (width * 2) / CARD_HEIGHT, 1);
    this.mesh.add(rim);
    return rim;
  }

  public setFocused(focused: boolean) {
    if (focused === (this.focusRim !== null)) return;
    this.focusRim?.removeFromParent();
    this.focusRim = focused ? this.addRim(FOCUS_RIM, FOCUS_RIM_WIDTH) : null;
  }

  // Clears both card movement and the winner emphasis when a snapshot, leave,
  // or fresh deal replaces the current presentation.
  public cancelPresentation() {
    this.positionTween?.stop();
    this.rotationTween?.stop();
    this.winnerTween?.stop();
    this.positionTween = null;
    this.rotationTween = null;
    this.winnerTween = null;
    this.setTrickWinner(false, 0);
  }

  public flip() {
    new TWEEN.Tween(this.mesh.rotation)
      .to({ y: this.mesh.rotation.y + Math.PI }, 600)
      .easing(TWEEN.Easing.Back.Out)
      .start();
  }
}
