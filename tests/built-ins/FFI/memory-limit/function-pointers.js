/*---
description: >
  A function made of a native address keeps a native record until the engine
  ends, and it counts against the memory limit. A refused one leaves nothing
  behind: asked for again once there is room, the same address gives a
  function, and the same one each time.
features: [FFI, Goccia.gc]
---*/

const thousand = Array.from({ length: 1000 }, (_, i) => i);
const times = (thousands, make) => {
  for (const i of thousand.slice(0, thousands)) for (const k of thousand) make(1000 * i + k);
};

describe("function pointers under the memory limit", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
  const negate = lib.symbol("negate_i32");

  test("are refused once they fill it, and a refused one can be had later", () => {
    // let go of after the refusal, so that the test has room to go on
    const room = [new ArrayBuffer(4 * 1024 * 1024)];
    let made = 0;
    let refusal = null;
    try {
      // (none of these is called: only the first is a function's address)
      times(1000, (i) => {
        Unary.at(negate.offset(i));
        made++;
      });
    } catch (error) {
      refusal = error;
    }
    room.length = 0;
    expect(refusal).toBeInstanceOf(RangeError);
    expect(made > 1000).toBe(true);
    const later = Unary.at(negate.offset(made));
    expect(later.address).toBe(negate.address + made);
    expect(Unary.at(negate.offset(made))).toBe(later);
    expect(Unary.at(negate)(5)).toBe(-5);
  });
});
