/*---
description: >
  A function made of a native address keeps a native record until the engine
  ends, and it counts against the memory limit. A refused one leaves nothing
  behind: asked for again once there is room, the same address gives a
  function, and the same one each time.
features: [FFI, Goccia.gc]
---*/

import { refusalOf } from "./helpers/fill.js";

describe("function pointers under the memory limit", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
  const negate = lib.symbol("negate_i32");

  test("are refused once they fill it, and a refused one can be had later", () => {
    let made = 0;
    const refusal = refusalOf(1000, (i) => {
      // (none of these is called: only the first is a function's address)
      Unary.at(negate.offset(i));
      made++;
    });
    expect(refusal).toBeInstanceOf(RangeError);
    expect(made > 1000).toBe(true);
    const later = Unary.at(negate.offset(made));
    expect(later.address).toBe(negate.address + made);
    expect(Unary.at(negate.offset(made))).toBe(later);
    expect(Unary.at(negate)(5)).toBe(-5);
  });
});
