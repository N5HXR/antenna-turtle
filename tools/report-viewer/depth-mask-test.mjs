import assert from "node:assert/strict";
import * as THREE from "three";
import {
  conductorSurfaceSide,
  createMetalDepthMask,
  setModelVisibility,
} from "./depth-mask.js";

const geometry = new THREE.BoxGeometry(1, 1, 1);
const mask = createMetalDepthMask(geometry, "coax");
assert.equal(mask.geometry, geometry);
assert.equal(mask.name, "coax depth mask");
assert.equal(mask.renderOrder, -100);
assert.equal(mask.material.colorWrite, false);
assert.equal(mask.material.depthTest, true);
assert.equal(mask.material.depthWrite, true);
assert.equal(mask.material.side, THREE.DoubleSide);
assert.equal(mask.material.polygonOffset, true);
assert.equal(mask.material.polygonOffsetFactor, 1);
assert.equal(mask.material.polygonOffsetUnits, 1);
const boxNonIndexed = geometry.toNonIndexed();
const boxPositions = boxNonIndexed.attributes.position.array;
assert.equal(conductorSurfaceSide("solid", boxPositions), THREE.FrontSide);
const reversed = new Float32Array(boxPositions.length);
for (let offset = 0; offset < boxPositions.length; offset += 9)
  reversed.set([
    ...boxPositions.slice(offset, offset + 3),
    ...boxPositions.slice(offset + 6, offset + 9),
    ...boxPositions.slice(offset + 3, offset + 6),
  ], offset);
assert.equal(conductorSurfaceSide("solid", reversed), THREE.BackSide);
assert.equal(conductorSurfaceSide("surface", boxPositions), THREE.DoubleSide);

const modelGroup = new THREE.Group();
const metalDepthGroup = new THREE.Group();
setModelVisibility(modelGroup, metalDepthGroup, false);
assert.equal(modelGroup.visible, false);
assert.equal(metalDepthGroup.visible, false);
setModelVisibility(modelGroup, metalDepthGroup, true);
assert.equal(modelGroup.visible, true);
assert.equal(metalDepthGroup.visible, true);
setModelVisibility(modelGroup, metalDepthGroup, true, true);
assert.equal(modelGroup.visible, false);
assert.equal(metalDepthGroup.visible, true);

geometry.dispose();
boxNonIndexed.dispose();
mask.material.dispose();
console.log("depth mask tests passed");
