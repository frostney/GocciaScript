/*---
description: Math.acosh
features: [Math.acosh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.acosh", () => {
  test("returns the inverse hyperbolic cosine within its domain", () => {
    expect(Math.acosh(1)).toBe(0);
    expect(Math.acosh(Number.MAX_VALUE)).toBeCloseTo(710.4758600739439, 12);
  });

  test("handles values outside its domain, infinities, and NaN", () => {
    expect(Math.acosh(0.5)).toBeNaN();
    expect(Math.acosh(-Infinity)).toBeNaN();
    expect(Math.acosh(Infinity)).toBe(Infinity);
    expect(Math.acosh(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.acosh gives the same bits on every platform", () => {
  expect(Math.acosh(11.76)).toBe(3.156038505732102);
  expect(Math.acosh(6.512)).toBe(2.560845610259653);
  expect(Math.acosh(3.824)).toBe(2.016891919999292);
  expect(checksum((x) => Math.acosh(x))).toBe(3468998188);
});
