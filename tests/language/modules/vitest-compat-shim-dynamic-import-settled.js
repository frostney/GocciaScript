/*---
description: >
  vi.dynamicImportSettled throws an Error naming its reason instead of being
  absent (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

describe("vi.dynamicImportSettled, which the shim does not implement", () => {
  test("throws an Error that names the shim", () => {
    expect(() => vi.dynamicImportSettled()).toThrow(Error);
    expect(() => vi.dynamicImportSettled()).toThrow(
      "vi.dynamicImportSettled is not supported by the GocciaScript vitest compatibility shim",
    );
  });

  test("its error says what to do instead", () => {
    expect(() => vi.dynamicImportSettled()).toThrow("Await the promise import() returns instead");
  });
});
