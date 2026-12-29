/*---
description: >
  A relative import in a virtual module names the module at its address. With none registered there it is a missing
  module, though the working directory has a file of that name (the repository's README.md, when the suite runs from its
  root).
features: [modules, dynamic-import, import-attributes]
---*/

import * as imports from "mem:/dir/imports.js";
import * as bare from "bare-name";
import neighbour from "mem:/dir/neighbour.js";

describe("a relative import in a virtual module", () => {
  test("is the module registered at the address", () => {
    expect(neighbour).toBe("the module at the address");
  });

  test("is a missing module when none is, never a file", async () => {
    await expect(imports.load[0]()).rejects.toThrow('Module not found: "./README.md"');
    await expect(imports.load[1]()).rejects.toThrow('Module not found: "../README.md"');
    await expect(bare.load()).rejects.toThrow('Module not found: "./README.md"');
  });

  test("fails to link when it is static", async () => {
    await expect(import("mem:/dir/static.js")).rejects.toThrow('Module not found: "./README.md"');
    await expect(import("mem:/dir/re-export.js")).rejects.toThrow('Module not found: "./README.md"');
  });

  test("names the address that import.meta.resolve gives", () => {
    expect(imports.names).toEqual(["mem:/dir/README.md", "mem:/README.md"]);
    expect(bare.name).toBe("README.md");
  });
});
