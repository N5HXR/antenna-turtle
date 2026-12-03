import assert from "node:assert/strict";
import { tessellateAxisAlignedTriangle } from "./surface-tessellation.js";

const coordinates = [[0, 1, 2], [-1, 0, 1], [0, 1, 2]];
const result = tessellateAxisAlignedTriangle([
  [0, 0, 0], [2, 0, 0], [2, 0, 2],
], coordinates);
assert.equal(result.normalAxis, 1);
assert.deepEqual(result.tangentAxes, [0, 2]);
assert.equal(result.triangles.length, 4);
for (const triangle of result.triangles) {
  for (const point of triangle.points) {
    assert.equal(point[1], 0);
    assert.ok(point[0] >= 0 && point[0] <= 2);
    assert.ok(point[2] >= 0 && point[2] <= 2);
  }
  assert.equal(triangle.samplePoint[1], 0);
}

const rectangle = [
  [[0, 0, 0], [2, 0, 0], [2, 0, 2]],
  [[0, 0, 0], [2, 0, 2], [0, 0, 2]],
].flatMap(triangle => tessellateAxisAlignedTriangle(triangle, coordinates).triangles);
assert.equal(rectangle.length, 8);

assert.equal(tessellateAxisAlignedTriangle([
  [0, 0, 0], [1, 0, 0], [0, 1, 1],
], coordinates), null);

console.log("surface tessellation tests passed");
