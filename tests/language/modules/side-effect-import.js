/*---
description: >
  Side-effect imports evaluate their dependency and code after the import runs.
features: [modules]
---*/

import "./helpers/side-effect-marker.js";

const x = 1;

describe.runIf(typeof Goccia !== "undefined")("side-effect import", () => {
  test("side-effect dependency evaluates", () => {
    expect(globalThis.moduleSideEffectImportCount).toBe(1);
  });

  test("code after side-effect import executes", () => {
    expect(x).toBe(1);
  });

  test("a side-effect import with an embedded NUL fails as a missing module would", async () => {
    for (const [helper, specifier] of [
      ["./helpers/nul-static-middle.js", "./note.txt\0.js"],
      ["./helpers/nul-static-end.js", "./math-utils.js\0"],
    ]) {
      let caught = null;
      try {
        await import(helper);
      } catch (e) {
        caught = e;
      }
      expect(caught instanceof Error).toBe(true);
      expect(caught.message).toBe(`Module not found: "${specifier}"`);
    }
  });
});
