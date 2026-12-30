/*---
description: Math.expm1
features: [Math.expm1]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.expm1", () => {
  test("returns e raised to a value minus one", () => {
    expect(Math.expm1(1)).toBeCloseTo(Math.E - 1, 12);
    expect(Math.expm1(-1)).toBeCloseTo(1 / Math.E - 1, 12);
  });

  test("handles zeros, infinities, and NaN", () => {
    expect(Math.expm1(0)).toBe(0);
    expect(Object.is(Math.expm1(-0), -0)).toBe(true);
    expect(Math.expm1(Infinity)).toBe(Infinity);
    expect(Math.expm1(-Infinity)).toBe(-1);
    expect(Math.expm1(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.expm1 gives the same bits on every platform", () => {
  expect(Math.expm1(3.939)).toBe(50.36720839995942);
  expect(Math.expm1(0.4404)).toBe(0.553328425631882);
  expect(Math.expm1(0.3543)).toBe(0.42518267715622765);
  expect(checksum((x) => Math.expm1(x))).toBe(1057097720);
});
