/*---
description: Math.tanh
features: [Math.tanh]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.tanh", () => {
  test("returns the hyperbolic tangent", () => {
    expect(Math.tanh(1)).toBeCloseTo(0.7615941559557649, 12);
    expect(Math.tanh(-1)).toBeCloseTo(-0.7615941559557649, 12);
  });

  test("preserves signed zero and maps infinities to signed one", () => {
    expect(Math.tanh(0)).toBe(0);
    expect(Object.is(Math.tanh(-0), -0)).toBe(true);
    expect(Math.tanh(Infinity)).toBe(1);
    expect(Math.tanh(-Infinity)).toBe(-1);
    expect(Math.tanh(NaN)).toBeNaN();
  });

  test("retains precision for small inputs", () => {
    expect(Math.tanh(1e-20)).toBe(1e-20);
    expect(Math.tanh(-1e-20)).toBe(-1e-20);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.tanh gives the same bits on every platform", () => {
  expect(Math.tanh(0.1288)).toBe(0.12809245478360448);
  expect(Math.tanh(0.1348)).toBe(0.13398940582891605);
  expect(checksum((x) => Math.tanh(x))).toBe(2368427186);
});
