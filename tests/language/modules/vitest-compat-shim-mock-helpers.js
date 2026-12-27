/*---
description: >
  vi.isMockFunction and vi.defineHelper behave as Vitest 4.1.10's, and
  vi.mockObject and vi.dynamicImportSettled throw, each naming its reason,
  instead of being absent (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, mock, spyOn, test, vi } from "vitest";

describe("vi.isMockFunction", () => {
  test("is true for a mock or a spy", () => {
    expect(vi.isMockFunction(vi.fn())).toBe(true);
    expect(vi.isMockFunction(mock())).toBe(true);
    expect(vi.isMockFunction(vi.spyOn({ m: () => 1 }, "m"))).toBe(true);
    expect(vi.isMockFunction(spyOn({ m: () => 1 }, "m"))).toBe(true);
  });

  test("is false for anything else", () => {
    expect(vi.isMockFunction(() => {})).toBe(false);
    expect(vi.isMockFunction({ mock: {} })).toBe(false);
    expect(vi.isMockFunction(undefined)).toBe(false);
  });
});

describe("vi.defineHelper", () => {
  test("calls the function with the helper's receiver and arguments", () => {
    const helper = vi.defineHelper({ f(a, b) { return [this, a, b]; } }.f);
    const receiver = { helper };
    expect(receiver.helper(1, 2)).toEqual([receiver, 1, 2]);
  });

  test("an assertion it fails fails the test that called it", () => {
    const equal = vi.defineHelper((x, y) => { expect(x).toEqual(y); });
    expect(() => equal("left", "right")).toThrow("to equal");
  });

  test("a promise it returns is awaited in one of its own", async () => {
    const later = vi.defineHelper(async (x) => x * 2);
    const result = later(2);
    expect(result instanceof Promise).toBe(true);
    expect(await result).toBe(4);
  });
});

describe("the members the shim does not implement", () => {
  test("vi.mockObject throws and names the reason", () => {
    expect(() => vi.mockObject({ m: () => 1 })).toThrow(
      "vi.mockObject is not supported by the GocciaScript vitest compatibility shim",
    );
    expect(() => vi.mockObject({})).toThrow("deep automock");
  });

  test("vi.dynamicImportSettled throws and names the reason", () => {
    expect(() => vi.dynamicImportSettled()).toThrow(
      "vi.dynamicImportSettled is not supported by the GocciaScript vitest compatibility shim",
    );
    expect(() => vi.dynamicImportSettled()).toThrow("Await the promise import() returns instead");
  });
});
