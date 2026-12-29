/*---
description: >
  import.meta.resolve of a specifier that names a virtual module returns that module's import.meta.url, in every
  spelling of the name.
features: [modules, import-meta]
---*/

import * as imports from "mem:/dir/imports.js";
import * as bare from "bare-name";
import * as byPath from "./by-path.js";

describe("import.meta.resolve of a virtual module", () => {
  test("returns the URI that names it", () => {
    expect(import.meta.resolve("mem:/dir/imports.js")).toBe(imports.url);
  });

  test("returns the bare name that names it", () => {
    expect(import.meta.resolve("bare-name")).toBe(bare.url);
  });

  test("returns the file: URL of its path for a relative path", () => {
    expect(import.meta.resolve("./by-path.js")).toBe(byPath.url);
  });

  test("returns the file: URL of its path for an absolute path", () => {
    // a Windows path has no slash before its drive
    const path = decodeURIComponent(new URL(byPath.url).pathname).replace(/^\/(?=[A-Za-z]:)/, "");
    expect(import.meta.resolve(path)).toBe(byPath.url);
  });
});
