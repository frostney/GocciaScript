/*---
description: >
  An opened library keeps a native record with the path the script gave until
  the engine ends, also once it is closed, and it counts against the memory
  limit.
features: [FFI, Goccia.gc]
---*/

import { refusalOf } from "./helpers/fill.js";

describe("libraries under the memory limit", () => {
  const name = "fixtures/ffi/libfixture" + FFI.suffix;

  test("are refused once they fill it, and one can be opened later", () => {
    const long = "./".repeat(2000) + name;
    let opened = 0;
    const refusal = refusalOf(20, () => {
      FFI.open(long).close();
      opened++;
    });
    expect(refusal).toBeInstanceOf(RangeError);
    expect(opened > 100).toBe(true);
    const lib = FFI.open("./" + name);
    expect(lib.bind("add_i32", { args: ["i32", "i32"], returns: "i32" })(40, 2)).toBe(42);
    lib.close();
  });
});
