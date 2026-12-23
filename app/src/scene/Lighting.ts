import * as THREE from 'three';

export class Lighting {
  private scene: THREE.Scene;
  private directionalLight: THREE.DirectionalLight | null = null;

  constructor(scene: THREE.Scene) {
    this.scene = scene;
    this.setupLights();
    this.setupBackground();
  }

  private setupLights() {
    // The cards are unlit; the one light only throws their shadows, from high above
    this.directionalLight = new THREE.DirectionalLight(0xfffaf5, 0.5);
    this.directionalLight.position.set(0, 15, 2.5);
    this.directionalLight.castShadow = true;
    
    // Shadow configuration for soft, realistic shadows
    this.directionalLight.shadow.mapSize.width = 4096;
    this.directionalLight.shadow.mapSize.height = 4096;
    this.directionalLight.shadow.camera.near = 1;
    this.directionalLight.shadow.camera.far = 30;
    this.directionalLight.shadow.camera.left = -10;
    this.directionalLight.shadow.camera.right = 10;
    this.directionalLight.shadow.camera.top = 10;
    this.directionalLight.shadow.camera.bottom = -10;
    this.directionalLight.shadow.bias = -0.002;
    this.directionalLight.shadow.normalBias = 0.06;
    this.directionalLight.shadow.radius = 35;
    
    this.scene.add(this.directionalLight);
  }

  private setupBackground() {
    // Transparent background so CSS gradient shows through
    this.scene.background = null;
    this.scene.fog = null;
  }

  // Keeping this method for API compatibility, but it's a no-op now
  public setSpotlightTarget(_position: THREE.Vector3) {
    // No spotlight in zen style
  }

  public getDirectionalLight(): THREE.DirectionalLight | null {
    return this.directionalLight;
  }
}
