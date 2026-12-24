/*---
description: Math.log1p
features: [Math.log1p]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.log1p", () => {
  test("returns the natural logarithm of one plus its argument", () => {
    expect(Math.log1p(Math.E - 1)).toBeCloseTo(1, 12);
    expect(Math.log1p(1)).toBeCloseTo(Math.LN2, 12);
  });

  test("handles its domain boundary and special values", () => {
    expect(Math.log1p(0)).toBe(0);
    expect(Object.is(Math.log1p(-0), -0)).toBe(true);
    expect(Math.log1p(-1)).toBe(-Infinity);
    expect(Math.log1p(-1.1)).toBeNaN();
    expect(Math.log1p(Infinity)).toBe(Infinity);
    expect(Math.log1p(-Infinity)).toBeNaN();
    expect(Math.log1p(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.log1p gives the same bits on every platform", () => {
  expect(Math.log1p(2.223)).toBe(1.1703126028333009);
  expect(Math.log1p(0.3839)).toBe(0.3249056002497475);
  expect(checksum((x) => Math.log1p(x))).toBe(441979262);
});
