/*---
description: Math.log
features: [Math.log]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.log", () => {
  test("returns the natural logarithm", () => {
    expect(Math.log(Math.E)).toBeCloseTo(1, 12);
    expect(Math.log(1)).toBe(0);
  });

  test("handles its domain boundary and special values", () => {
    expect(Math.log(0)).toBe(-Infinity);
    expect(Math.log(-0)).toBe(-Infinity);
    expect(Math.log(-1)).toBeNaN();
    expect(Math.log(Infinity)).toBe(Infinity);
    expect(Math.log(-Infinity)).toBeNaN();
    expect(Math.log(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.log gives the same bits on every platform", () => {
  expect(Math.log(3.025)).toBe(1.1069110914828046);
  expect(Math.log(13.55)).toBe(2.6063865473257097);
  expect(Math.log(37.09)).toBe(3.6133473915014998);
  expect(checksum((x) => Math.log(x))).toBe(2527266390);
});
