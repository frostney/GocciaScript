/*---
description: Math.sin method returns the sine of a number
features: [Math.sin]
---*/

import { checksum } from "./helpers/checksum.js";

test("Math.sin", () => {
  expect(Math.sin(0)).toBe(0);
  expect(Object.is(Math.sin(-0), -0)).toBe(true);
  expect(Math.sin(Math.PI / 2)).toBeCloseTo(1, 10);
  expect(Math.sin(Math.PI)).toBeCloseTo(0, 10);
  expect(Math.sin((3 * Math.PI) / 2)).toBeCloseTo(-1, 10);

  expect(Math.sin(NaN)).toBeNaN();
  expect(Math.sin(Infinity)).toBeNaN();
  expect(Math.sin(-Infinity)).toBeNaN();
});

test("Math.sin coerces its argument", () => {
  expect(Math.sin("0")).toBe(0);
  expect(() => Math.sin(1n)).toThrow(TypeError);
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.sin gives the same bits on every platform", () => {
  expect(Math.sin(-1.319)).toBe(-0.9684664403504657);
  expect(Math.sin(1.007)).toBe(0.8452324541068216);
  expect(Math.sin(-7.464)).toBe(-0.9249160422514553);
  expect(checksum((x) => Math.sin(x))).toBe(3114362364);
});
