import assert from "node:assert/strict";
import { adjacentYeeSample, coordinateBracket, planarPhasorAt } from "./surface-sampling.js";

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

assert.deepEqual(coordinateBracket([4, 2, 0], 1), [1, 2, 0.5]);
assert.deepEqual(coordinateBracket([0.25], 1), [0, 0, 0]);

// Charge and current dumps use staggered grids. Interpolate the normal
// complex component at a display vertex on the current grid.
const charge = {
  capture: { x: [0, 2], y: [0, 4], z: [1] },
  nx: 2, ny: 2, sampleCount: 4,
  real: [0, 0, 0, 0, 0, 0, 0, 0, 1, 3, 5, 7],
  imaginary: [0, 0, 0, 0, 0, 0, 0, 0, -2, -6, -10, -14],
};
assert.deepEqual(planarPhasorAt(charge, 2, [1, 1, 0.95]), { real: 3, imaginary: -6 });
assert.deepEqual(planarPhasorAt(charge, 2, [-1, 5, 0.95]), { real: 5, imaginary: -10 });

console.log("surface sampling tests passed");
