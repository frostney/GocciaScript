// On 32-bit Windows the callers in this file expect a callback that removes its
// own arguments from the stack, as the Windows API does. They return -1 when
// the stack has moved over a call. Elsewhere there is one convention for both,
// and `stdcall` changes nothing.
describe("FFI.callback with stdcall", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  afterAll(() => lib.close());

  const DigitsCallback = FFI.callback({
    args: ["i32", "i32", "i32"],
    returns: "i32",
    stdcall: true,
  });
  const repeatDigits = lib.bind("ffi_stdcall_repeat_digits", {
    args: [DigitsCallback, "i32"],
    returns: "i32",
  });
  const digits = (a, b, c) => a * 100 + b * 10 + c;
  // What C got, also when the engine throws instead of returning it.
  const lastResult = lib.bind("ffi_get_repeat_digits_result", { args: [], returns: "i32" });

  test("keeps the caller's stack in place over many calls", () => {
    expect(repeatDigits(digits, 1)).toBe(23);
    expect(repeatDigits(digits, 1000)).toBe(49973000);
  });

  test("takes a persistent callback as well", () => {
    const callback = DigitsCallback.create(digits);
    try {
      expect(repeatDigits(callback, 1000)).toBe(49973000);
    } finally {
      callback.close();
    }
  });

  test("returns a floating-point number", () => {
    const ScaleCallback = FFI.callback({
      args: ["f64", "i32"],
      returns: "f64",
      stdcall: true,
    });
    const repeatScale = lib.bind("ffi_stdcall_repeat_scale", {
      args: [ScaleCallback, "i32"],
      returns: "f64",
    });

    expect(repeatScale((value, factor) => value * factor, 1000)).toBe(249750);
  });

  test("returns a structure through the caller's pointer", () => {
    const LargeVector = FFI.struct({ first: "f64", second: "f64", third: "f64" });
    const VectorCallback = FFI.callback({
      args: [LargeVector, "i32"],
      returns: LargeVector,
      stdcall: true,
    });
    const repeatVector = lib.bind("ffi_stdcall_repeat_vector", {
      args: [VectorCallback, "i32"],
      returns: "f64",
    });

    const result = repeatVector(
      (value, factor) =>
        LargeVector.create({
          first: value.first + factor,
          second: value.second + 2 * factor,
          third: value.third + 3 * factor,
        }),
      10,
    );
    expect(result).toBe(112131);
  });

  test("takes no arguments", () => {
    const EmptyCallback = FFI.callback({ stdcall: true });
    const repeatEmpty = lib.bind("ffi_stdcall_repeat_empty", {
      args: [EmptyCallback, "i32"],
      returns: "i32",
    });
    let calls = 0;

    expect(repeatEmpty(() => { calls++; }, 100)).toBe(100);
    expect(calls).toBe(100);
  });

  test("keeps the stack in place when the callback throws", () => {
    let calls = 0;

    expect(() =>
      repeatDigits(() => {
        calls++;
        throw new RangeError("callback failed");
      }, 1000),
    ).toThrow(RangeError);
    expect(calls).toBe(1);
    expect(lastResult()).toBe(0);
  });

  test("keeps the stack in place on another thread, whose calls are refused", () => {
    const repeatOnForeignThread = lib.bind(
      "ffi_stdcall_repeat_digits_on_foreign_thread",
      { args: [DigitsCallback, "i32"], returns: "void" },
    );

    expect(() => repeatOnForeignThread(digits, 1000)).toThrow(TypeError);
    expect(lastResult()).toBe(0);
  });

  test("a callback with `stdcall: false` or without it is cdecl", () => {
    const results = [{}, { stdcall: false }, { stdcall: undefined }].map((option) => {
      const CdeclCallback = FFI.callback({
        args: ["i32", "i32", "i32"],
        returns: "i32",
        ...option,
      });
      const repeatCdecl = lib.bind("ffi_cdecl_repeat_digits", {
        args: [CdeclCallback, "i32"],
        returns: "i32",
      });
      return repeatCdecl(digits, 1000);
    });
    expect(results).toEqual([49973000, 49973000, 49973000]);
  });

  test("throws a TypeError for a value that is not a boolean", () => {
    for (const stdcall of [1, 0, "true", null, {}]) {
      expect(() => FFI.callback({ args: [], returns: "void", stdcall })).toThrow(TypeError);
    }
  });

  test("passes on what a getter of `stdcall` throws", () => {
    const definition = {
      get stdcall() {
        throw new RangeError("no convention");
      },
    };
    expect(() => FFI.callback(definition)).toThrow(RangeError);
  });
});

describe.runIf(FFI.suffix === ".dll")("FFI.callback with stdcall in the Windows API", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  afterAll(() => lib.close());

  test("EnumWindows calls back for every window", () => {
    const EnumProc = FFI.callback({
      args: ["pointer", "pointer"],
      returns: "i32",
      stdcall: true,
    });
    const enumerateWindows = lib.bind("ffi_stdcall_enumerate_windows", {
      args: [EnumProc, "i32"],
      returns: "i32",
    });
    const values = [];

    const completed = enumerateWindows((window, value) => {
      values.push(value.address);
      return 1;
    }, 42);

    expect(completed).toBe(1);
    expect(values.length).toBeGreaterThan(0);
    expect(values.every((value) => value === 42)).toBe(true);
  });
});
