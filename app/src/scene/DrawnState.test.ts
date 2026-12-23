import * as THREE from "three";
import { describe, expect, it } from "vitest";
import { DrawnState } from "./DrawnState";
import { Card } from "../game/Card";

const table = () => {
  const scene = new THREE.Scene();
  const camera = new THREE.PerspectiveCamera(38, 1.6);
  const card = new Card("spades", "J", new THREE.Texture(), new THREE.Texture());
  const light = new THREE.DirectionalLight();
  scene.add(card.mesh, light);
  const drawn = new DrawnState();
  drawn.changed(scene, camera);
  return { scene, camera, card, light, changed: () => drawn.changed(scene, camera) };
};
type Table = ReturnType<typeof table>;
const paint = ({ card }: Table) =>
  ((card.mesh.children[0] as THREE.Mesh).material as THREE.MeshBasicMaterial[])[4];

const changes: Array<[string, (t: Table) => void]> = [
  ["a card moves", (t) => t.card.setPosition(1, 0, 0, true)],
  ["a card turns", (t) => t.card.setRotation(0, 0, 0.1, true)],
  ["a card grows", (t) => t.card.mesh.scale.setScalar(1.1)],
  ["a card is dimmed", (t) => t.card.setDimmed(true)],
  ["a card wins the trick", (t) => t.card.setTrickWinner(true, 0)],
  ["a card comes in front of another", (t) => (t.card.mesh.children[0].renderOrder = 100)],
  ["a card leaves the table", (t) => t.scene.remove(t.card.mesh)],
  ["a card is swapped for another", (t) => {
    t.scene.remove(t.card.mesh);
    t.scene.add(new Card("hearts", "7", new THREE.Texture(), new THREE.Texture()).mesh);
  }],
  ["something is hidden", (t) => (t.card.mesh.visible = false)],
  ["a texture arrives", (t) => (paint(t).map!.needsUpdate = true)],
  ["a texture is replaced", (t) => (paint(t).map = new THREE.Texture())],
  ["a material is rebuilt", (t) => (paint(t).needsUpdate = true)],
  ["the light moves", (t) => (t.light.position.x = 3)],
  ["the camera moves", (t) => (t.camera.position.z = 4)],
  ["the window's shape changes", (t) => {
    t.camera.aspect = 0.5;
    t.camera.updateProjectionMatrix();
  }],
];

describe("whether the table needs drawing again", () => {
  it("does not while nothing changes", () => {
    const still = table();
    expect(still.changed()).toBe(false);
    expect(still.changed()).toBe(false);
  });

  it.each(changes)("does once when %s", (_, change) => {
    const t = table();
    change(t);
    expect(t.changed()).toBe(true);
    expect(t.changed()).toBe(false);
  });
});
