/*---
description: Math.acos
features: [Math.acos]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.acos", () => {
  test("returns inverse cosine values at domain boundaries", () => {
    expect(Math.acos(1)).toBe(0);
    expect(Math.acos(0)).toBeCloseTo(Math.PI / 2, 12);
    expect(Math.acos(-1)).toBeCloseTo(Math.PI, 12);
  });

  test("returns NaN outside its domain and for non-finite invalid values", () => {
    expect(Math.acos(1.0001)).toBeNaN();
    expect(Math.acos(-1.0001)).toBeNaN();
    expect(Math.acos(Infinity)).toBeNaN();
    expect(Math.acos(-Infinity)).toBeNaN();
    expect(Math.acos(NaN)).toBeNaN();
  });

  test("coerces its argument to a number", () => {
    expect(Math.acos("1")).toBe(0);
    expect(Math.acos(null)).toBeCloseTo(Math.PI / 2, 12);
    expect(() => Math.acos(1n)).toThrow(TypeError);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.acos gives the same bits on every platform", () => {
  expect(Math.acos(-0.4511)).toBe(2.038793812187107);
  expect(Math.acos(0.2492)).toBe(1.31894222008088);
  expect(Math.acos(-0.162)).toBe(1.7335134161828516);
  expect(checksum((x) => Math.acos(x))).toBe(309031047);
});
