/*---
description: >
  A vi.mock of a CommonJS package or of a .cjs file replaces it, though an
  import of either is refused when nothing is mocked or vi.unmock is last.
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

import { commonjsLabel } from "pkg-commonjs";
import { viaCommonJS } from "pkg-commonjs-dep";
import { loaded } from "./helpers/mocked.cjs";
import * as byPath from "./node_modules/pkg-commonjs/index.js";

vi.mock("pkg-commonjs", () => ({ commonjsLabel: "mocked commonjs" }));
vi.mock("./helpers/mocked.cjs", () => ({ loaded: "mocked .cjs" }));

vi.mock("./helpers/unmocked.cjs", () => ({ value: "not applied" }));
vi.unmock("./helpers/unmocked.cjs");
vi.mock("pkg-commonjs/helper.js", () => ({ label: "not applied" }));
vi.unmock("pkg-commonjs/helper.js");

// written out at each import(): a computed specifier would need a read grant
const messageOf = (loading) =>
  loading.then(() => "", (error) => `${error.constructor.name}: ${error.message}`);

describe("vi.mock of CommonJS", () => {
  test("replaces a package for the test file and for another package", () => {
    expect(commonjsLabel).toBe("mocked commonjs");
    expect(viaCommonJS()).toBe("dep>mocked commonjs");
  });

  test("the package's name and its file reach one mocked module", async () => {
    expect(byPath.commonjsLabel).toBe("mocked commonjs");
    expect(await import("pkg-commonjs")).toBe(byPath);
    expect(import.meta.resolve("pkg-commonjs")).toBe(
      import.meta.resolve("./node_modules/pkg-commonjs/index.js"),
    );
  });

  test("replaces a .cjs file, which never runs", async () => {
    expect(loaded).toBe("mocked .cjs");
    expect((await import("./helpers/mocked.cjs")).loaded).toBe("mocked .cjs");
    expect(globalThis.__cjsMockedLoaded).toBe(undefined);
  });

  test("an unmocked one is refused as CommonJS", async () => {
    expect(await messageOf(import("./helpers/unmocked.cjs"))).toBe(
      'Error: Module "./helpers/unmocked.cjs" is a CommonJS file; GocciaScript loads only ES modules',
    );
    expect(await messageOf(import("pkg-commonjs/helper.js"))).toBe(
      'Error: Package "pkg-commonjs" resolved to a CommonJS file (helper.js); GocciaScript loads only ES modules',
    );
  });
});
