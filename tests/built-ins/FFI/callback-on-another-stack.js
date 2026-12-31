// The native function calls back on a stack of its own, as a library with coroutines does. The stack ends where the
// engine's thread's does not, and a recursion in the callback has to end before it.
describe("a callback on another stack", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const I32Callback = FFI.callback({ args: ["i32"], returns: "i32" });
  const callOnAnotherStack = lib.bind("ffi_call_on_another_stack", {
    args: [I32Callback, "i32", "i32", "bool"],
    returns: "i32",
  });
  // C answers -1 when a call has moved its stack, as on 32-bit Windows one with the wrong convention does.
  const StdcallCallback = FFI.callback({ args: ["i32", "i32", "i32"], returns: "i32", stdcall: true });
  const repeatOnAnotherStack = lib.bind("ffi_stdcall_repeat_digits_on_another_stack", {
    args: [StdcallCallback, "i32", "i32", "bool"],
    returns: "i32",
  });
  const KIB = 1024;

  // How deep a recursion through a built-in gets.
  const depth = () => {
    let deepest = 0;
    const down = (level) => {
      deepest = level;
      [1].map(() => down(level + 1));
    };
    expect(() => down(1)).toThrow(RangeError);
    return deepest;
  };

  afterAll(() => lib.close());

  test("runs, and gives its result", () => {
    expect(callOnAnotherStack((value) => value * 2, 21, 128 * KIB, true)).toBe(42);
  });

  test("ends a recursion with a RangeError, and leaves the thread's own limits as they were", () => {
    const before = depth();
    const small = callOnAnotherStack(depth, 0, 256 * KIB, true);
    const large = callOnAnotherStack(depth, 0, 4096 * KIB, true);
    expect(small).toBeGreaterThan(5);
    expect(large).toBeGreaterThan(small * 4);
    const after = depth();
    expect(after).toBeGreaterThan(before * 0.9);
    expect(after).toBeLessThan(before * 1.1);
  });

  test("nests, each on a stack of its own", () => {
    const nested = (level) =>
      level === 0 ? 0 : 1 + callOnAnotherStack(nested, level - 1, 1024 * KIB, true);
    expect(callOnAnotherStack(nested, 5, 1024 * KIB, true)).toBe(5);
  });

  test("throws what the callback throws", () => {
    expect(() =>
      callOnAnotherStack(() => {
        throw new SyntaxError("from the callback");
      }, 0, 1024 * KIB, true),
    ).toThrow(SyntaxError);
  });

  test("does the same for a callback with stdcall", () => {
    const before = depth();
    let deepest = 0;
    const sum = repeatOnAnotherStack((a, b, c) => {
      deepest = depth();
      return a * 100 + b * 10 + c;
    }, 3, 1024 * KIB, true);
    expect(sum).toBe(369);
    expect(deepest).toBeGreaterThan(5);
    expect(deepest).toBeLessThan(before);
    expect(depth()).toBeGreaterThan(before * 0.9);
    expect(() =>
      repeatOnAnotherStack(() => {
        throw new SyntaxError("from the callback");
      }, 3, 1024 * KIB, true),
    ).toThrow(SyntaxError);
  });

  // Windows knows where a fiber's stack ends.
  test.skipIf(FFI.suffix === ".dll")("refuses to run on a stack without a guard page", () => {
    let calls = 0;
    expect(() =>
      callOnAnotherStack(() => {
        calls += 1;
        return 1;
      }, 0, 1024 * KIB, false),
    ).toThrow("nothing tells where it ends");
    expect(() =>
      repeatOnAnotherStack(() => {
        calls += 1;
        return 1;
      }, 3, 1024 * KIB, false),
    ).toThrow("nothing tells where it ends");
    expect(calls).toBe(0);
    expect(depth()).toBeGreaterThan(5);
  });
});
