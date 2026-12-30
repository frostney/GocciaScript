/*---
description: Math.atan2
features: [Math.atan2]
---*/

import { checksum } from "./helpers/checksum.js";

test("Math.atan2", () => {
  expect(Math.atan2(0, 1)).toBe(0);
  expect(Math.atan2(1, 0)).toBe(Math.PI / 2);
  expect(Number.isNaN(Math.atan2(NaN, 1))).toBe(true);
});

test("Math.atan2 preserves signed zero for y", () => {
  expect(Object.is(Math.atan2(-0, +0), -0)).toBe(true);
  expect(Object.is(Math.atan2(-0, 1), -0)).toBe(true);
  expect(Math.atan2(+0, -0)).toBe(Math.PI);
  expect(Math.atan2(-0, -0)).toBe(-Math.PI);
});

test("Math.atan2 is half pi where y is far larger than x, whatever the sign of x", () => {
  expect(Math.atan2(1e300, 1e-5)).toBe(Math.PI / 2);
  expect(Math.atan2(-1e300, 1e-5)).toBe(-Math.PI / 2);
  expect(Math.atan2(1e300, -1e-5)).toBe(Math.PI / 2);
  expect(Math.atan2(-1e300, -1e-5)).toBe(-Math.PI / 2);
});

test("Math.atan2 returns NaN for missing arguments", () => {
  expect(Number.isNaN(Math.atan2(1))).toBe(true);
});

test("Math.atan2 handles infinity quadrants", () => {
  expect(Math.atan2(Infinity, Infinity)).toBe(Math.PI / 4);
  expect(Math.atan2(Infinity, -Infinity)).toBe((3 * Math.PI) / 4);
  expect(Math.atan2(-Infinity, Infinity)).toBe(-Math.PI / 4);
  expect(Math.atan2(-Infinity, -Infinity)).toBe((-3 * Math.PI) / 4);
  expect(Object.is(Math.atan2(-1, Infinity), -0)).toBe(true);
  expect(Math.atan2(1, -Infinity)).toBe(Math.PI);
});

describe.runIf(typeof Goccia !== "undefined")("Math.atan2 across a collection", () => {
  // Reuses the memory a wrongly collected number leaves behind.
  const churn = () => Array.from({ length: 4000 }, (_, i) => i + 0.5);
  const fresh = (value) => ({ valueOf: () => [value][0] * 1 });
  const collecting = (value) => ({
    valueOf() {
      Goccia.gc();
      churn();
      return value;
    },
  });

  test("keeps the coerced y while x's valueOf collects", () => {
    expect(Math.atan2(fresh(-0.5), collecting(Infinity))).toBe(-0);
  });
});

// The engine computes this itself, never with the platform's C library: every platform gives these bits. Another engine
// may round differently.
test.runIf(typeof Goccia !== "undefined")("Math.atan2 gives the same bits on every platform", () => {
  expect(Math.atan2(3.64, 8.63)).toBe(0.3991439174389144);
  expect(Math.atan2(6.237, -5.076)).toBe(2.253927213737197);
  expect(checksum((x, y) => Math.atan2(x, y))).toBe(3760508592);
});
