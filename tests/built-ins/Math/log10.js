/*---
description: Math.log10
features: [Math.log10]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.log10", () => {
  test("returns the base-ten logarithm", () => {
    expect(Math.log10(1)).toBe(0);
    expect(Math.log10(100)).toBeCloseTo(2, 12);
    expect(Math.log10(1000)).toBeCloseTo(3, 12);
  });

  test("handles its domain boundary and special values", () => {
    expect(Math.log10(0)).toBe(-Infinity);
    expect(Math.log10(-0)).toBe(-Infinity);
    expect(Math.log10(-1)).toBeNaN();
    expect(Math.log10(Infinity)).toBe(Infinity);
    expect(Math.log10(-Infinity)).toBeNaN();
    expect(Math.log10(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.log10 gives the same bits on every platform", () => {
  expect(Math.log10(7.825)).toBe(0.8934843462184862);
  expect(Math.log10(1.429)).toBe(0.15503222879097026);
  expect(Math.log10(27.81)).toBe(1.4442009888641596);
  expect(checksum((x) => Math.log10(x))).toBe(4274602042);
});
