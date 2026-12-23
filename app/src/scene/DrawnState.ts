import * as THREE from "three";

// What the last drawn frame looked like, as a list of numbers: where everything
// is, and how it is painted. Comparing the scene itself means no animation has
// to remember to ask for a redraw.
export class DrawnState {
  private last: number[] = [];
  private next: number[] = [];

  // True when the scene or the camera would draw differently from last time.
  public changed(scene: THREE.Scene, camera: THREE.Camera): boolean {
    const now = this.next;
    now.length = 0;
    addPose(now, camera);
    now.push(...camera.projectionMatrix.elements);
    scene.traverseVisible((object) => {
      now.push(object.id, object.renderOrder);
      addPose(now, object);
      if (object instanceof THREE.Mesh) {
        for (const material of Array.isArray(object.material) ? object.material : [object.material]) {
          addPaint(now, material);
        }
      } else if (object instanceof THREE.DirectionalLight) {
        const { bias, normalBias, radius } = object.shadow;
        now.push(object.intensity, bias, normalBias, radius);
      }
    });
    const same = now.length === this.last.length && now.every((value, index) => value === this.last[index]);
    this.next = this.last;
    this.last = now;
    return !same;
  }
}

function addPose(into: number[], { position, quaternion, scale }: THREE.Object3D) {
  into.push(position.x, position.y, position.z);
  into.push(quaternion.x, quaternion.y, quaternion.z, quaternion.w);
  into.push(scale.x, scale.y, scale.z);
}

function addPaint(into: number[], material: THREE.Material) {
  into.push(material.id, material.version, material.opacity);
  const { color, map } = material as THREE.MeshBasicMaterial;
  if (color) into.push(color.r, color.g, color.b);
  if (map) into.push(map.id, map.version);
}
