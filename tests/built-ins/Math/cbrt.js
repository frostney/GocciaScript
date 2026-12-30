/*---
description: Math.cbrt
features: [Math.cbrt]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.cbrt", () => {
  test("returns cube roots for positive and negative values", () => {
    expect(Math.cbrt(27)).toBeCloseTo(3, 12);
    expect(Math.cbrt(-8)).toBeCloseTo(-2, 12);
    expect(Math.cbrt(0.125)).toBeCloseTo(0.5, 12);
  });

  test("the cube root of a cube is exact", () => {
    for (const n of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 100, 1000, 12345]) {
      expect(Math.cbrt(n * n * n)).toBe(n);
      expect(Math.cbrt(-n * n * n)).toBe(-n);
    }
  });

  test("preserves signed zero and infinities", () => {
    expect(Math.cbrt(0)).toBe(0);
    expect(Object.is(Math.cbrt(-0), -0)).toBe(true);
    expect(Math.cbrt(Infinity)).toBe(Infinity);
    expect(Math.cbrt(-Infinity)).toBe(-Infinity);
    expect(Math.cbrt(NaN)).toBeNaN();
  });

  test("coerces its argument", () => {
    expect(Math.cbrt("27")).toBeCloseTo(3, 12);
    expect(() => Math.cbrt(8n)).toThrow(TypeError);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.cbrt gives the same bits on every platform", () => {
  expect(Math.cbrt(4.925)).toBe(1.701382957697558);
  expect(Math.cbrt(44.91)).toBe(3.5545204596867648);
  expect(Math.cbrt(29.42)).toBe(3.0870776684700556);
  expect(checksum((x) => Math.cbrt(x))).toBe(1778554783);
});
