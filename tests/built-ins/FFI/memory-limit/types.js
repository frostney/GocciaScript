/*---
description: >
  A type a script makes keeps native records until the engine ends, and they
  count against the memory limit.
features: [FFI, Goccia.gc]
---*/

import { refusalOf } from "./helpers/fill.js";

describe("FFI types under the memory limit", () => {
  test("are refused once they fill it, and the earlier ones still work", () => {
    let made = 0;
    let last = null;
    const refusal = refusalOf(200, () => {
      last = FFI.callback({ args: ["i32", "f64"], returns: "i32" });
      made++;
    });
    expect(refusal).toBeInstanceOf(RangeError);
    expect(made > 1000).toBe(true);
    expect(last.kind).toBe("callback");
    const Point = FFI.struct({ x: "f64", y: "f64" });
    expect(Point.create({ x: 1, y: 2 }).y).toBe(2);
  });
});
