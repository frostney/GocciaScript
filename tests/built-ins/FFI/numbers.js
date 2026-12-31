describe("FFI numbers", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const identity = lib.bind("identity_i32", { args: ["i32"], returns: "i32" });
  const add = lib.bind("add_i32", { args: ["i32", "i32"], returns: "i32" });
  const addDoubles = lib.bind("add_f64", { args: ["f64", "f64"], returns: "f64" });
  const messageOf = (run) => {
    try {
      run();
    } catch (error) {
      return error.name + ": " + error.message;
    }
    return "no error";
  };

  afterAll(() => lib.close());

  test("another type of value is a TypeError, and is not converted", () => {
    let converted = 0;
    const converts = { valueOf: () => ++converted, [Symbol.toPrimitive]: () => ++converted };
    for (const wrong of ["x", "5", "", undefined, null, true, {}, [], [5], () => 5, 5n, Symbol("5"), converts]) {
      expect(() => identity(wrong)).toThrow(TypeError);
      expect(() => addDoubles(1, wrong)).toThrow(TypeError);
    }
    expect(converted).toBe(0);
  });

  test("a number an integer type cannot hold is a RangeError", () => {
    for (const wrong of [0.5, -1.9, NaN, Infinity, -Infinity, 2 ** 31, -(2 ** 31) - 1]) {
      expect(() => identity(wrong)).toThrow(RangeError);
    }
    expect(identity(2 ** 31 - 1)).toBe(2147483647);
    expect(identity(-(2 ** 31))).toBe(-2147483648);
    expect(Object.is(identity(-0), 0)).toBe(true);
    expect(identity(5.0)).toBe(5);
  });

  test("each integer type has its own range", () => {
    for (const [type, low, high] of [
      ["i8", -128, 127],
      ["u8", 0, 255],
      ["i16", -32768, 32767],
      ["u16", 0, 65535],
      ["i32", -2147483648, 2147483647],
      ["u32", 0, 4294967295],
    ]) {
      const Holder = FFI.struct({ value: type });
      expect(Holder.create({ value: low }).value).toBe(low);
      expect(Holder.create({ value: high }).value).toBe(high);
      expect(() => Holder.create({ value: low - 1 })).toThrow(RangeError);
      expect(() => Holder.create({ value: high + 1 })).toThrow(RangeError);
    }
    // The bits of a signed result, as the unsigned number C means.
    expect(FFI.struct({ value: "u32" }).create({ value: ~0 >>> 0 }).value).toBe(4294967295);
  });

  test("a float type takes every Number", () => {
    expect(addDoubles(NaN, 1)).toBeNaN();
    expect(addDoubles(Infinity, 1)).toBe(Infinity);
    expect(Object.is(addDoubles(-0, -0), -0)).toBe(true);
    expect(FFI.struct({ value: "f32" }).create({ value: 1e300 }).value).toBe(Infinity);
  });

  test("the error names the function and the argument", () => {
    expect(messageOf(() => add(1, "x"))).toBe(
      "TypeError: FFI function add_i32: argument 2 (i32) must be an integer from -2147483648 to 2147483647, got a string",
    );
    expect(messageOf(() => add(1.5, 1))).toBe(
      "RangeError: FFI function add_i32: argument 1 (i32) must be an integer from -2147483648 to 2147483647, got 1.5",
    );
    expect(messageOf(() => addDoubles(1, null))).toBe(
      "TypeError: FFI function add_f64: argument 2 (f64) must be a number, got null",
    );
    expect(messageOf(() => addDoubles({}, 1))).toContain("got an object");
    expect(messageOf(() => addDoubles(undefined, 1))).toContain("got undefined");
    const isNull = lib.bind("is_null", { args: ["pointer"], returns: "i32" });
    expect(messageOf(() => isNull(5))).toBe(
      "TypeError: FFI function is_null: argument 1 must be an ArrayBuffer, TypedArray, FFI value, FFIPointer, or null",
    );
  });

  test("the error names the field, or the element", () => {
    const Sized = FFI.struct({ width: "u16", pixels: FFI.array("u8", 3) });
    const sized = Sized.create();
    expect(messageOf(() => { sized.width = "wide"; })).toBe(
      "TypeError: FFI field width (u16) must be an integer from 0 to 65535, got a string",
    );
    expect(messageOf(() => { sized.pixels[2] = 256; })).toBe(
      "RangeError: FFI array element 2 (u8) must be an integer from 0 to 255, got 256",
    );
    expect(messageOf(() => FFI.struct({ owner: "pointer" }).create({ owner: 4 }))).toContain("FFI field owner must be");
  });

  test("a function pointer has no name to give", () => {
    const Binary = FFI.callback({ args: ["i32", "i32"], returns: "i32" });
    expect(messageOf(() => Binary.at(lib.symbol("add_i32"))(1, "x"))).toContain("FFI function pointer: argument 2 (i32)");
  });

  test("a callback's result is checked the same way", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const call = lib.bind("ffi_v2_call_i32_callback", { args: [Unary, "i32"], returns: "i32" });
    expect(call((value) => value * 2, 21)).toBe(42);
    expect(messageOf(() => call(() => "42", 1))).toContain("TypeError: FFI callback result (i32) must be");
    expect(() => call(() => undefined, 1)).toThrow(TypeError);
    expect(() => call(() => 1.5, 1)).toThrow(RangeError);
    const Notify = FFI.callback({ args: [], returns: "void" });
    const notify = lib.bind("ffi_v2_callback_then_pointer", { args: [Notify], returns: "pointer" });
    expect(notify(() => "ignored").isNull).toBe(false);
  });

  test("a variadic value is checked as the type given for it", () => {
    const sum = lib.bind("ffi_variadic_sum_i32", { args: ["i32"], variadic: true, returns: "i32" });
    expect(sum(3, FFI.varargs(["i8", "u16", "bool"], [-1, 65535, true]))).toBe(65535);
    expect(sum(2, FFI.varargs(["u8", "i16"], [255, -1]))).toBe(254);
    expect(() => sum(1, FFI.varargs(["i8"], [128]))).toThrow(RangeError);
    expect(() => sum(1, FFI.varargs(["i32"], ["1"]))).toThrow(TypeError);
    expect(messageOf(() => sum(1, FFI.varargs(["i8"], ["1"])))).toContain("argument 2 (i8)");
  });

  test("bool and utf8string still convert", () => {
    const select = lib.bind("ffi_v2_select_by_flag", { args: ["bool", "i32"], returns: "i32" });
    expect(select("yes", 5)).toBe(5);
    expect(select(undefined, 5)).toBe(-5);
    const length = lib.bind("string_length", { args: ["utf8string"], returns: "i32" });
    expect(length(12345)).toBe(5);
  });
});
