/*---
description: Math.asinh
features: [Math.asinh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.asinh", () => {
  test("returns the inverse hyperbolic sine", () => {
    expect(Math.asinh(Math.sinh(-0.25))).toBeCloseTo(-0.25, 15);
    expect(Math.asinh(1)).toBeCloseTo(0.881373587019543, 12);
  });

  test("preserves signed zero and infinities", () => {
    expect(Math.asinh(0)).toBe(0);
    expect(Object.is(Math.asinh(-0), -0)).toBe(true);
    expect(Math.asinh(Infinity)).toBe(Infinity);
    expect(Math.asinh(-Infinity)).toBe(-Infinity);
    expect(Math.asinh(NaN)).toBeNaN();
  });

  test("retains precision for small inputs", () => {
    expect(Math.asinh(1e-20)).toBe(1e-20);
    expect(Math.asinh(-1e-20)).toBe(-1e-20);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.asinh gives the same bits on every platform", () => {
  expect(Math.asinh(-3.74)).toBe(-2.0296447824661916);
  expect(Math.asinh(-3.041)).toBe(-1.8313326733381645);
  expect(Math.asinh(-4.287)).toBe(-2.1620678579755674);
  expect(checksum((x) => Math.asinh(x))).toBe(3075225927);
});
