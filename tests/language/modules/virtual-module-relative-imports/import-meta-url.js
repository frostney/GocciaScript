/*---
description: >
  import.meta.url of a virtual module is its address, for a bare name as for a URI. Only a module named by a file path
  has a file: URL.
features: [modules, import-meta]
---*/

import * as imports from "mem:/dir/imports.js";
import * as bare from "bare-name";
import * as deep from "bare-name/deep";
import * as byPath from "./by-path.js";

describe("import.meta.url of a virtual module", () => {
  test("is its address, a bare name's too", () => {
    expect(imports.url).toBe("mem:/dir/imports.js");
    expect(bare.url).toBe("bare-name");
    expect(deep.url).toBe("bare-name/deep");
    expect(deep.name).toBe("bare-name/README.md");
  });

  test("is a file: URL when its name is a file path", () => {
    expect(byPath.url).toBe(import.meta.resolve("./by-path.js"));
    expect(byPath.url.startsWith("file:///")).toBe(true);
  });
});
