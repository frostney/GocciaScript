/*---
description: >
  vi.isMockFunction is true for a mock or a spy and false for anything else,
  as Vitest 4.1.10's is (#1278).
features: [modules, runtime-modules]
---*/

import { describe, expect, mock, spyOn, test, vi } from "vitest";

describe("vi.isMockFunction", () => {
  test("is true for vi.fn and mock", () => {
    expect(vi.isMockFunction(vi.fn())).toBe(true);
    expect(vi.isMockFunction(mock())).toBe(true);
  });

  test("is true for vi.spyOn and spyOn", () => {
    expect(vi.isMockFunction(vi.spyOn({ m: () => 1 }, "m"))).toBe(true);
    expect(vi.isMockFunction(spyOn({ m: () => 1 }, "m"))).toBe(true);
  });

  test("is false for a plain function", () => {
    expect(vi.isMockFunction(() => {})).toBe(false);
  });

  test("is false for an object with a mock property", () => {
    expect(vi.isMockFunction({ mock: {} })).toBe(false);
  });

  test("is false for undefined", () => {
    expect(vi.isMockFunction(undefined)).toBe(false);
  });
});
