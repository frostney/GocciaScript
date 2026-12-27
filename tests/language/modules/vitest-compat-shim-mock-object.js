/*---
description: >
  vi.mockObject throws an Error naming its reason instead of being absent
  (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

describe("vi.mockObject, which the shim does not implement", () => {
  test("throws an Error that names the shim", () => {
    expect(() => vi.mockObject({ m: () => 1 })).toThrow(Error);
    expect(() => vi.mockObject({ m: () => 1 })).toThrow(
      "vi.mockObject is not supported by the GocciaScript vitest compatibility shim",
    );
  });

  test("its error names the deep automock it would need", () => {
    expect(() => vi.mockObject({})).toThrow("deep automock");
  });
});
