/*---
description: Math.atanh
features: [Math.atanh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.atanh", () => {
  test("returns known inverse hyperbolic tangent values within its domain", () => {
    expect(Math.atanh(0.5)).toBeCloseTo(0.5493061443340548, 15);
    expect(Math.atanh(-0.5)).toBeCloseTo(-0.5493061443340548, 15);
  });

  test("handles domain boundaries and out-of-domain values", () => {
    expect(Math.atanh(1)).toBe(Infinity);
    expect(Math.atanh(-1)).toBe(-Infinity);
    expect(Math.atanh(1.1)).toBeNaN();
    expect(Math.atanh(-1.1)).toBeNaN();
    expect(Math.atanh(Infinity)).toBeNaN();
    expect(Math.atanh(NaN)).toBeNaN();
  });

  test("preserves signed zero", () => {
    expect(Math.atanh(0)).toBe(0);
    expect(Object.is(Math.atanh(-0), -0)).toBe(true);
  });

  test("retains precision for small inputs", () => {
    expect(Math.atanh(1e-20)).toBe(1e-20);
    expect(Math.atanh(-1e-20)).toBe(-1e-20);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.atanh gives the same bits on every platform", () => {
  expect(Math.atanh(0.2111)).toBe(0.21432237321298045);
  expect(Math.atanh(-0.1621)).toBe(-0.1635426153047936);
  expect(Math.atanh(0.1942)).toBe(0.1966981056778226);
  expect(checksum((x) => Math.atanh(x))).toBe(3324549347);
});
