/*---
description: Math.tan method returns the tangent of a number
features: [Math.tan]
---*/

import { checksum } from "./helpers/checksum.js";

test("Math.tan", () => {
  expect(Math.tan(0)).toBe(0);
  expect(Object.is(Math.tan(-0), -0)).toBe(true);
  expect(Math.tan(Math.PI / 4)).toBeCloseTo(1, 10);
  expect(Math.tan(Math.PI)).toBeCloseTo(0, 10);
  expect(Math.tan(-Math.PI / 4)).toBeCloseTo(-1, 10);

  expect(Math.tan(NaN)).toBeNaN();
  expect(Math.tan(Infinity)).toBeNaN();
  expect(Math.tan(-Infinity)).toBeNaN();
});

test("Math.tan coerces its argument", () => {
  expect(Math.tan("0")).toBe(0);
  expect(() => Math.tan(1n)).toThrow(TypeError);
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.tan gives the same bits on every platform", () => {
  expect(Math.tan(2.2)).toBe(-1.3738230567687948);
  expect(Math.tan(-5.756)).toBe(0.5821422545368495);
  expect(Math.tan(2.217)).toBe(-1.3258531460065117);
  expect(checksum((x) => Math.tan(x))).toBe(4087721737);
});
