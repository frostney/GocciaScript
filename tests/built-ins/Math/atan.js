/*---
description: Math.atan
features: [Math.atan]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.atan", () => {
  test("returns inverse tangent values", () => {
    expect(Math.atan(0)).toBe(0);
    expect(Object.is(Math.atan(-0), -0)).toBe(true);
    expect(Math.atan(1)).toBeCloseTo(Math.PI / 4, 12);
    expect(Math.atan(-1)).toBeCloseTo(-Math.PI / 4, 12);
  });

  test("handles infinities and NaN", () => {
    expect(Math.atan(Infinity)).toBeCloseTo(Math.PI / 2, 12);
    expect(Math.atan(-Infinity)).toBeCloseTo(-Math.PI / 2, 12);
    expect(Math.atan(NaN)).toBeNaN();
  });

  test("coerces its argument to a number", () => {
    expect(Math.atan("1")).toBeCloseTo(Math.PI / 4, 12);
    expect(Math.atan(null)).toBe(0);
    expect(() => Math.atan(1n)).toThrow(TypeError);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.atan gives the same bits on every platform", () => {
  expect(Math.atan(-3.608)).toBe(-1.300421362474423);
  expect(Math.atan(-3.475)).toBe(-1.290597334841046);
  expect(Math.atan(3.272)).toBe(1.2741884020659184);
  expect(checksum((x) => Math.atan(x))).toBe(1307232223);
});
