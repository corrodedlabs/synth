import * as THREE from 'three';
import * as TWEEN from '@tweenjs/tween.js';
import { DrawnState } from './DrawnState';

export class SceneManager {
  public scene: THREE.Scene;
  public camera: THREE.PerspectiveCamera;
  public readonly domElement: HTMLCanvasElement;
  private renderer: THREE.WebGLRenderer | null = null;
  private webglFailed = false;
  private resizeObserver: ResizeObserver;
  private drawn = new DrawnState();
  // The picture may be gone or the wrong size, whatever the scene says: draw it.
  private redraw = true;

  constructor(canvasContainer: HTMLElement) {
    // Scene setup
    this.scene = new THREE.Scene();

    // Camera setup - Position to show hand prominently in lower third
    this.camera = new THREE.PerspectiveCamera(
      38, // Narrower FOV for more elegant framing like mockup
      window.innerWidth / window.innerHeight, // Aspect ratio
      0.1, // Near plane
      100 // Far plane
    );
    // Camera position to show hand arc prominently at bottom, play area in center
    // Raised and pulled back to show full scene composition
    this.updateCameraForViewport();

    // Mount the canvas right away so pointer handlers and layout math have it,
    // but defer creating the WebGL context until the first frame behind a real
    // table (not while the opaque start screen is up, or in headless crawlers).
    this.domElement = document.createElement("canvas");
    this.domElement.style.width = `${window.innerWidth}px`;
    this.domElement.style.height = `${window.innerHeight}px`;
    canvasContainer.appendChild(this.domElement);

    // Handle resize
    this.resizeObserver = new ResizeObserver(() => this.onResize());
    this.resizeObserver.observe(canvasContainer);
    window.addEventListener("resize", () => this.onResize());
    // A phone may have dropped the picture while the tab was away.
    const drawAgain = () => {
      this.redraw = true;
    };
    document.addEventListener("visibilitychange", drawAgain);
    window.addEventListener("pageshow", drawAgain);
    this.domElement.addEventListener("webglcontextrestored", drawAgain);
  }

  // Whether the browser can draw the table right now. Asked again, it tries again.
  public canDraw(): boolean {
    this.webglFailed = false;
    const renderer = this.ensureRenderer();
    return renderer !== null && !renderer.getContext().isContextLost();
  }

  // Tells when the browser takes the drawing away (a graphics driver restart, a phone short of memory), and
  // when it gives it back, which it usually does by itself.
  public onPictureLost(changed: (lost: boolean) => void) {
    this.domElement.addEventListener("webglcontextlost", () => changed(true));
    this.domElement.addEventListener("webglcontextrestored", () => changed(false));
  }

  private ensureRenderer(): THREE.WebGLRenderer | null {
    if (this.renderer || this.webglFailed) return this.renderer;
    try {
      const renderer = new THREE.WebGLRenderer({
        canvas: this.domElement,
        antialias: true,
        powerPreference: "high-performance",
        alpha: true, // Allow CSS gradient background to show through
      });
      renderer.setSize(window.innerWidth, window.innerHeight);
      renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
      renderer.setClearColor(0x000000, 0);

      // Enable shadow mapping for floating card shadows
      renderer.shadowMap.enabled = true;
      renderer.shadowMap.type = THREE.PCFSoftShadowMap;

      this.renderer = renderer;
    } catch {
      this.webglFailed = true;
    }
    return this.renderer;
  }

  private onResize() {
    const width = window.innerWidth;
    const height = window.innerHeight;

    this.updateCameraForViewport();
    this.redraw = true; // resizing a canvas clears it

    if (this.renderer) {
      this.renderer.setSize(width, height);
      this.renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
    } else {
      this.domElement.style.width = `${width}px`;
      this.domElement.style.height = `${height}px`;
    }
  }

  // The default framing is tuned for landscape. Portrait screens get a wider
  // FOV and a camera pulled up/back so the hand fan and trick stay in frame.
  private updateCameraForViewport() {
    const aspect = window.innerWidth / window.innerHeight;
    this.camera.aspect = aspect;
    if (aspect < 1) {
      const portrait = THREE.MathUtils.clamp(1 / aspect, 1, 2.2);
      this.camera.fov = Math.min(38 * portrait, 70);
      this.camera.position.set(0, 5.9 + 0.8 * (portrait - 1), 6.4 + 1.6 * (portrait - 1));
    } else {
      this.camera.fov = 38;
      this.camera.position.set(0, 5.9, 6.4);
    }
    this.camera.lookAt(0, 0.15, 0.1);
    this.camera.updateProjectionMatrix();
  }

  // Runs every frame, and draws only when the picture would be different: a
  // table at rest costs next to nothing.
  public update() {
    TWEEN.update();
    const renderer = this.ensureRenderer();
    if (!renderer) return;
    if (!this.drawn.changed(this.scene, this.camera) && !this.redraw) return;
    this.redraw = false;
    renderer.render(this.scene, this.camera);
  }
}
