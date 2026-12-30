/*---
description: >
  import.meta.url of a virtual module is its address, for a bare name as for a URI. Only a module named by a file path
  has a file: URL.
features: [modules, import-meta]
---*/

import * as imports from "mem:/dir/imports.js";
import * as bare from "bare-name";
import * as deep from "bare-name/deep";
import * as late from "bare-name/late";
import * as byPath from "./by-path.js";

describe("import.meta.url of a virtual module", () => {
  test("is the URI that names it", () => {
    expect(imports.url).toBe("mem:/dir/imports.js");
  });

  test("is the bare name that names it", () => {
    expect(bare.url).toBe("bare-name");
  });

  test("is the whole of a bare name with a path", () => {
    expect(deep.url).toBe("bare-name/deep");
  });

  test("is a file: URL when its name is a file path", () => {
    expect(byPath.url).toBe(import.meta.resolve("./by-path.js"));
    expect(byPath.url.startsWith("file:///")).toBe(true);
  });

  test("is its address after reads that ran out of stack", () => {
    let failed = 0;
    // the first reads are at the limit, and each later one has a frame more
    const readOnTheWayBack = () => {
      try {
        readOnTheWayBack();
      } catch {}
      try {
        late.meta();
      } catch {
        failed++;
      }
    };
    readOnTheWayBack();
    expect(failed).toBeGreaterThan(0);
    expect(late.meta().url).toBe("bare-name/late");
    expect(late.meta().resolve("./b.js")).toBe("bare-name/b.js");
  });
});
