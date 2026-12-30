/*---
description: Math.log2
features: [Math.log2]
---*/

import { checksum } from "./helpers/checksum.js";

describe("Math.log2", () => {
  test("returns exact integers for powers of two", () => {
    expect(Math.log2(1)).toBe(0);
    expect(Math.log2(2)).toBe(1);
    expect(Math.log2(8)).toBe(3);
    expect(Math.log2(1024)).toBe(10);
  });

  test("handles zero, negative values, infinities, and NaN", () => {
    expect(Math.log2(0)).toBe(-Infinity);
    expect(Math.log2(-0)).toBe(-Infinity);
    expect(Math.log2(-1)).toBeNaN();
    expect(Math.log2(Infinity)).toBe(Infinity);
    expect(Math.log2(-Infinity)).toBeNaN();
    expect(Math.log2(NaN)).toBeNaN();
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.log2 gives the same bits on every platform", () => {
  expect(Math.log2(1.225)).toBe(0.292781749227846);
  expect(Math.log2(12.79)).toBe(3.676944359106912);
  expect(Math.log2(47.62)).toBe(5.573495715495609);
  expect(checksum((x) => Math.log2(x))).toBe(830117897);
});
