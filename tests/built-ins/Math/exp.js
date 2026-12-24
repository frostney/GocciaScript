/*---
description: Math.exp
features: [Math.exp]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.exp", () => {
  test("returns e raised to its argument", () => {
    expect(Math.exp(0)).toBe(1);
    expect(Math.exp(1)).toBeCloseTo(Math.E, 12);
    expect(Math.exp(-1)).toBeCloseTo(1 / Math.E, 12);
  });

  test("handles infinities and NaN", () => {
    expect(Math.exp(Infinity)).toBe(Infinity);
    expect(Math.exp(-Infinity)).toBe(0);
    expect(Math.exp(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.exp gives the same bits on every platform", () => {
  expect(Math.exp(-1.58)).toBe(0.20597509820488347);
  expect(Math.exp(3.643)).toBe(38.20628382038237);
  expect(Math.exp(-0.3331)).toBe(0.7166985207200149);
  expect(checksum((x) => Math.exp(x))).toBe(2784938146);
});
