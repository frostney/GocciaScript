/*---
description: Math.asin
features: [Math.asin]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.asin", () => {
  test("returns inverse sine values at domain boundaries", () => {
    expect(Math.asin(1)).toBeCloseTo(Math.PI / 2, 12);
    expect(Math.asin(-1)).toBeCloseTo(-Math.PI / 2, 12);
    expect(Math.asin(0)).toBe(0);
    expect(Object.is(Math.asin(-0), -0)).toBe(true);
  });

  test("returns NaN outside its domain and for non-finite invalid values", () => {
    expect(Math.asin(1.0001)).toBeNaN();
    expect(Math.asin(-1.0001)).toBeNaN();
    expect(Math.asin(Infinity)).toBeNaN();
    expect(Math.asin(-Infinity)).toBeNaN();
    expect(Math.asin(NaN)).toBeNaN();
  });

  test("coerces its argument to a number", () => {
    expect(Math.asin("0")).toBe(0);
    expect(Math.asin(null)).toBe(0);
    expect(() => Math.asin(1n)).toThrow(TypeError);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.asin gives the same bits on every platform", () => {
  expect(Math.asin(0.5498)).toBe(0.5821247830106759);
  expect(Math.asin(-0.9051)).toBe(-1.1316148466267335);
  expect(Math.asin(-0.8035)).toBe(-0.9331514483659253);
  expect(checksum((x) => Math.asin(x))).toBe(2952327664);
});
