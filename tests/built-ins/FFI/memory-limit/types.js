/*---
description: >
  A type a script makes keeps native records until the engine ends, and they
  count against the memory limit. One with more elements than fit is refused
  before its records are made.
features: [FFI, Goccia.gc]
---*/

const thousand = Array.from({ length: 1000 }, (_, i) => i);
const times = (thousands, make) => {
  for (const i of thousand.slice(0, thousands)) for (const k of thousand) make(1000 * i + k);
};

describe("FFI types under the memory limit", () => {
  test("are refused once they fill it, and the earlier ones still work", () => {
    // let go of after the refusal, so that the test has room to go on
    const room = [new ArrayBuffer(4 * 1024 * 1024)];
    let made = 0;
    let last = null;
    let refusal = null;
    try {
      times(200, () => {
        last = FFI.callback({ args: ["i32", "f64"], returns: "i32" });
        made++;
      });
    } catch (error) {
      refusal = error;
    }
    room.length = 0;
    expect(refusal).toBeInstanceOf(RangeError);
    expect(made > 1000).toBe(true);
    expect(last.kind).toBe("callback");
    const Point = FFI.struct({ x: "f64", y: "f64" });
    expect(Point.create({ x: 1, y: 2 }).y).toBe(2);
  });
});
