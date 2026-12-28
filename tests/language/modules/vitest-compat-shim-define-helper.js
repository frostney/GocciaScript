/*---
description: >
  vi.defineHelper returns a function that calls the helper with its receiver
  and arguments, as Vitest 4.1.10's does (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

describe("vi.defineHelper", () => {
  test("calls the function with the helper's receiver and arguments", () => {
    const helper = vi.defineHelper({ f(a, b) { return [this, a, b]; } }.f);
    const receiver = { helper };
    expect(receiver.helper(1, 2)).toEqual([receiver, 1, 2]);
  });

  test("an assertion it fails throws to the test that called it", () => {
    const equal = vi.defineHelper((x, y) => { expect(x).toEqual(y); });
    expect(() => equal("left", "right")).toThrow(Error);
    expect(() => equal("left", "right")).toThrow("to equal");
  });

  test("a promise it returns is awaited in one of its own", async () => {
    const later = vi.defineHelper(async (x) => x * 2);
    const result = later(2);
    expect(result instanceof Promise).toBe(true);
    expect(await result).toBe(4);
  });
});
