/*---
description: >
  import(), import.meta.url and import.meta.resolve in a vi.mock factory
  resolve from the test file, not from the module it replaces.
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

import { load, loadJSON, resolved, url } from "./helpers/mock-target.js";

vi.mock("./helpers/mock-target.js", () => ({
  load: () => import("./helpers/default-arrow.js"),
  loadJSON: () => import("./helpers/config.json", { with: { type: "json" } }),
  resolved: import.meta.resolve("./helpers/default-arrow.js"),
  url: import.meta.url,
}));

describe("a vi.mock factory", () => {
  test("import() resolves from the test file and shares its module records", async () => {
    expect(await load()).toBe(await import("./helpers/default-arrow.js"));
    expect((await loadJSON()).default).toBe(
      (await import("./helpers/config.json", { with: { type: "json" } })).default,
    );
  });

  test("import.meta is the test file's", () => {
    expect(url).toBe(import.meta.url);
    expect(resolved).toBe(import.meta.resolve("./helpers/default-arrow.js"));
  });
});
