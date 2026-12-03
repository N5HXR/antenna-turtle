import assert from "node:assert/strict";
import { adjacentYeeSample } from "./surface-sampling.js";

const coordinates = [
  [-0.003, -0.0025, -0.002, -0.00175, -0.0015, 0],
  [-0.003, 0, 0.003],
  [-0.01, 0, 0.01],
];
const point = [-0.002, 0, 0];

const plus = adjacentYeeSample(coordinates, point, [1, 0, 0], 1, 0.002);
assert.deepEqual(plus.point, [-0.001875, 0, 0]);
assert.ok(Math.abs(plus.offset - 0.000125) < 1e-15);
assert.equal(plus.adaptive, true);

const minus = adjacentYeeSample(coordinates, point, [1, 0, 0], -1, 0.002);
assert.deepEqual(minus.point, [-0.0022500000000000003, 0, 0]);
assert.ok(Math.abs(minus.offset - 0.00025) < 1e-15);

const reversed = adjacentYeeSample(coordinates, point, [-1, 0, 0], 1, 0.002);
assert.deepEqual(reversed.point, minus.point);

const diagonal = adjacentYeeSample(coordinates, point, [Math.SQRT1_2, Math.SQRT1_2, 0], 1, 0.002);
assert.equal(diagonal.adaptive, false);
assert.ok(Math.abs(diagonal.point[0] - (-0.002 + Math.SQRT1_2 * 0.002)) < 1e-15);

const edge = adjacentYeeSample(coordinates, [-0.003, 0, 0], [-1, 0, 0], 1, 0.002);
assert.equal(edge.adaptive, false);

console.log("surface sampling tests passed");
