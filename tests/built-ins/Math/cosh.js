/*---
description: Math.cosh
features: [Math.cosh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.cosh", () => {
  test("returns the hyperbolic cosine", () => {
    expect(Math.cosh(0)).toBe(1);
    expect(Math.cosh(1)).toBeCloseTo(1.5430806348152437, 12);
    expect(Math.cosh(-1)).toBeCloseTo(Math.cosh(1), 12);
  });

  test("handles infinities and NaN", () => {
    expect(Math.cosh(Infinity)).toBe(Infinity);
    expect(Math.cosh(-Infinity)).toBe(Infinity);
    expect(Math.cosh(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.cosh gives the same bits on every platform", () => {
  expect(Math.cosh(-4.444)).toBe(42.56323469711761);
  expect(Math.cosh(-3.972)).toBe(26.554720832544586);
  expect(Math.cosh(3.594)).toBe(18.203395323633753);
  expect(checksum((x) => Math.cosh(x))).toBe(592760499);
});
