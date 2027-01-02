/*---
description: >
  A callback's native signature counts against the memory limit until the
  callback is closed: 200,000 of them, about 60 MB, can be made and closed one
  after the other under a 32 MiB limit. One that closes itself still returns
  its value.
features: [FFI, Goccia.gc]
---*/

import { times } from "./helpers/fill.js";

describe("callbacks under the memory limit", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
  const call = lib.bind("ffi_v2_call_i32_callback", { args: [Unary, "i32"], returns: "i32" });

  afterAll(() => lib.close());

  test("give their memory back when they are closed", () => {
    times(200, () => Unary.create((value) => value).close());
    expect(call((value) => value + 1, 41)).toBe(42);
  });

  test("give it back after a call that made them", () => {
    let sum = 0;
    times(50, () => { sum += call((value) => value, 1); });
    expect(sum).toBe(50000);
  });

  test("return their value when they close themselves", () => {
    const once = Unary.create((value) => {
      once.close();
      return value * 2;
    });
    try {
      expect(call(once, 21)).toBe(42);
      expect(once.closed).toBe(true);
      expect(() => call(once, 21)).toThrow(TypeError);
    } finally {
      once.close();
    }
  });

  test("keep their signature while an outer call of them runs", () => {
    let depth = 0;
    const nested = Unary.create((value) => {
      depth++;
      if (depth === 1) return call(nested, value) + 1;
      nested.close();
      return value * 2;
    });
    try {
      expect(call(nested, 20)).toBe(41);
      expect(depth).toBe(2);
    } finally {
      nested.close();
    }
  });
});
