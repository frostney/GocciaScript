/*---
description: >
  A bound function keeps a native record until the engine ends, and it counts
  against the memory limit: binding in a loop ends in a catchable RangeError.
  Before, a million bindings took 558 MB under a 64 MiB limit.
features: [FFI, Goccia.gc]
---*/

import { refusalOf } from "./helpers/fill.js";

describe("bound functions under the memory limit", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const signature = { args: ["i32", "i32"], returns: "i32" };

  test("are refused once they fill it, and the earlier ones still work", () => {
    let bound = 0;
    let last = null;
    const refusal = refusalOf(200, () => {
      last = lib.bind("add_i32", signature);
      bound++;
    });
    expect(refusal).toBeInstanceOf(RangeError);
    expect(bound > 1000).toBe(true);
    expect(last(40, 2)).toBe(42);
    expect(lib.bind("add_i32", signature)(1, 2)).toBe(3);
  });
});
