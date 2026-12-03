import assert from "node:assert/strict";
import {
  resolveCurrentReference,
  scaleCurrentMagnitude,
  scaleSignedCurrent,
} from "./current-scale.js";

assert.equal(resolveCurrentReference("auto", 2, 7), 7);
assert.equal(resolveCurrentReference("fixed", 2, 7), 2);
assert.equal(resolveCurrentReference("fixed", 2, 7, true), 7);
assert.equal(resolveCurrentReference("fixed", 0, 7), 7);
assert.equal(resolveCurrentReference("fixed", Number.NaN, 7), 7);

assert.equal(scaleCurrentMagnitude(2, 2, "log", -40), 1);
assert.equal(scaleCurrentMagnitude(0.02, 2, "log", -40), 0);
assert.equal(scaleCurrentMagnitude(0.2, 2, "log", -40), 0.5);
assert.equal(scaleCurrentMagnitude(4, 2, "linear", -40), 1);

assert.equal(scaleSignedCurrent(0.2, 2, "log", -40), 0.5);
assert.equal(scaleSignedCurrent(-0.2, 2, "log", -40), -0.5);
assert.equal(scaleSignedCurrent(-4, 2, "linear", -40), -1);

console.log("current scale tests passed");
