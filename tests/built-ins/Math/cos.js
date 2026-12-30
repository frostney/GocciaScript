/*---
description: Math.cos method returns the cosine of a number
features: [Math.cos]
---*/

import { checksum } from "./helpers/checksum.js";

test("Math.cos", () => {
  expect(Math.cos(0)).toBeCloseTo(1, 10);
  expect(Math.cos(Math.PI / 2)).toBeCloseTo(0, 10);
  expect(Math.cos(Math.PI)).toBeCloseTo(-1, 10);
  expect(Math.cos((3 * Math.PI) / 2)).toBeCloseTo(0, 10);

  expect(Math.cos(NaN)).toBeNaN();
  expect(Math.cos(Infinity)).toBeNaN();
  expect(Math.cos(-Infinity)).toBeNaN();
});

test("Math.cos coerces its argument", () => {
  expect(Math.cos("0")).toBe(1);
  expect(() => Math.cos(1n)).toThrow(TypeError);
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.cos gives the same bits on every platform", () => {
  expect(Math.cos(-8.487)).toBe(-0.5915809933082505);
  expect(Math.cos(7.615)).toBe(0.23671332574818008);
  expect(Math.cos(1e22)).toBe(0.523214785395139);
  expect(checksum((x) => Math.cos(x))).toBe(1033205531);
});
