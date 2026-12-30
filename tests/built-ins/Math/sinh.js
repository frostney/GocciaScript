/*---
description: Math.sinh
features: [Math.sinh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.sinh", () => {
  test("returns the hyperbolic sine", () => {
    expect(Math.sinh(1)).toBeCloseTo(1.1752011936438014, 12);
    expect(Math.sinh(-1)).toBeCloseTo(-1.1752011936438014, 12);
  });

  test("preserves signed zero and infinities", () => {
    expect(Math.sinh(0)).toBe(0);
    expect(Object.is(Math.sinh(-0), -0)).toBe(true);
    expect(Math.sinh(Infinity)).toBe(Infinity);
    expect(Math.sinh(-Infinity)).toBe(-Infinity);
    expect(Math.sinh(NaN)).toBeNaN();
  });

  test("retains precision for small inputs", () => {
    expect(Math.sinh(1e-20)).toBe(1e-20);
    expect(Math.sinh(-1e-20)).toBe(-1e-20);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.sinh gives the same bits on every platform", () => {
  expect(Math.sinh(-1.867)).toBe(-3.157136975598033);
  expect(Math.sinh(0.3733)).toBe(0.38203068311205796);
  expect(Math.sinh(-3.266)).toBe(-13.08407271949651);
  expect(checksum((x) => Math.sinh(x))).toBe(2204208015);
});
