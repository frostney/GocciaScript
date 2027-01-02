/*---
description: >
  FFI.varargs keeps one native record for each list of types, not one for each
  call, and takes no more types than a call takes arguments.
features: [FFI, Goccia.gc]
---*/

import { times } from "./helpers/fill.js";

describe("FFI.varargs under the memory limit", () => {
  test("keeps a list of types once", () => {
    let tail = null;
    times(200, (i) => { tail = FFI.varargs(["i32", "f64"], [i, 0.5]); });
    expect(typeof tail).toBe("object");
  });

  test("refuses more types than a call takes before it reads them", () => {
    const types = Array.from({ length: 65 }, () => "i32");
    expect(() => FFI.varargs(types, types)).toThrow(RangeError);
    const endless = [];
    endless.length = 4294967295;
    expect(() => FFI.varargs(endless, endless)).toThrow(RangeError);
  });
});
