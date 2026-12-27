/*---
description: >
  vi.mockObject and vi.dynamicImportSettled throw an Error naming their reason
  instead of being absent (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

describe("the vi members the shim does not implement", () => {
  test("vi.mockObject throws an Error that names the shim", () => {
    expect(() => vi.mockObject({ m: () => 1 })).toThrow(Error);
    expect(() => vi.mockObject({ m: () => 1 })).toThrow(
      "vi.mockObject is not supported by the GocciaScript vitest compatibility shim",
    );
  });

  test("vi.mockObject's error names the deep automock it would need", () => {
    expect(() => vi.mockObject({})).toThrow("deep automock");
  });

  test("vi.dynamicImportSettled throws an Error that names the shim", () => {
    expect(() => vi.dynamicImportSettled()).toThrow(Error);
    expect(() => vi.dynamicImportSettled()).toThrow(
      "vi.dynamicImportSettled is not supported by the GocciaScript vitest compatibility shim",
    );
  });

  test("vi.dynamicImportSettled's error says what to do instead", () => {
    expect(() => vi.dynamicImportSettled()).toThrow("Await the promise import() returns instead");
  });
});
