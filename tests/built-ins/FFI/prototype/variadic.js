describe("FFILibrary.prototype.bind (variadic signatures)", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  afterAll(() => lib.close());

  test("calls an integer variadic function through an explicit typed tail", () => {
    const sum = lib.bind("ffi_variadic_sum_i32", {
      args: ["i32"],
      variadic: true,
      returns: "i32",
    });

    expect(
      sum(
        5,
        FFI.varargs(
          ["i8", "u8", "i16", "u16", "bool"],
          [-1, 2, -3, 4, true],
        ),
      ),
    ).toBe(3);
    expect(sum(0, FFI.varargs([], []))).toBe(0);
  });

  test("applies C default argument promotions to the variadic tail", () => {
    const checksum = lib.bind("ffi_variadic_promotions", {
      args: ["utf8string"],
      variadic: true,
      returns: "f64",
    });

    expect(
      checksum(
        "four",
        FFI.varargs(
          ["bool", "i8", "f32", "utf8string"],
          [true, 3, 2.5, "six"],
        ),
      ),
    ).toBe(13.5);
  });

  test("passes a floating-point fixed argument of a variadic function", () => {
    const scaledSum = lib.bind("ffi_variadic_scaled_sum_f64", {
      args: ["f64", "i32"],
      variadic: true,
      returns: "f64",
    });

    expect(
      scaledSum(0.5, 3, FFI.varargs(["f64", "f32", "f64"], [1, 2.5, 6.5])),
    ).toBe(5);
    expect(scaledSum(2, 0, FFI.varargs([], []))).toBe(0);
  });

  test("classifies aggregate values in a variadic tail", () => {
    const Point = FFI.struct({ x: "f64", y: "f64" });
    const OtherPoint = FFI.struct({ x: "f64", y: "f64" });
    const checksum = lib.bind("ffi_variadic_point_checksum", {
      args: ["i32"],
      variadic: true,
      returns: "f64",
    });

    expect(
      checksum(
        2,
        FFI.varargs(
          [Point, Point],
          [
            Point.create({ x: 1, y: 2 }),
            Point.create({ x: 10, y: 20 }),
          ],
        ),
      ),
    ).toBe(33);
    // The fourth point starts in the last argument register, so on Windows
    // ARM64 it is split between x7 and the stack.
    expect(
      checksum(
        4,
        FFI.varargs(
          [Point, Point, Point, Point],
          [
            Point.create({ x: 1, y: 2 }),
            Point.create({ x: 10, y: 20 }),
            Point.create({ x: 100, y: 200 }),
            Point.create({ x: 1000, y: 2000 }),
          ],
        ),
      ),
    ).toBe(3333);
    expect(() =>
      checksum(
        1,
        FFI.varargs(
          [Point],
          [OtherPoint.create({ x: 1, y: 2 })],
        ),
      ),
    ).toThrow(TypeError);
  });

  // On ARM64 the ninth fixed integer is on the stack. On ARM macOS it takes four bytes there, and the variadic tail
  // starts at the next multiple of eight.
  const three = { first: 11, second: 12, third: 13 };
  const Bytes3 = FFI.struct({ first: "u8", second: "u8", third: "u8" });
  const Int3 = FFI.struct({ first: "i32", second: "i32", third: "i32" });
  const Float2 = FFI.struct({ first: "f32", second: "f32" });
  const Double3 = FFI.struct({ first: "f64", second: "f64", third: "f64" });
  const Int5 = FFI.struct({ a: "i32", b: "i32", c: "i32", d: "i32", e: "i32" });
  test.each([
    ["an i32", 0, "i32", 111213],
    ["a struct of three u8", 1, Bytes3, Bytes3.create(three)],
    ["a struct of three i32", 2, Int3, Int3.create(three)],
    ["a struct of two f32", 3, Float2, Float2.create({ first: 11, second: 1213 })],
    ["a struct of three f64", 4, Double3, Double3.create(three)],
    ["a struct of five i32", 5, Int5, Int5.create({ a: 11, b: 0, c: 12, d: 0, e: 13 })],
  ])("passes %s in a variadic tail after a fixed argument on the stack", (_, kind, type, value) => {
    const spilled = lib.bind("ffi_variadic_spilled", {
      args: ["i32", "i32", "i32", "i32", "i32", "i32", "i32", "i32", "i32"],
      variadic: true,
      returns: "f64",
    });

    expect(spilled(1, 2, 3, 4, 5, 6, 7, 8, kind, FFI.varargs([type, "i32"], [value, 14]))).toBe(11121314);
  });

  test("validates the explicit variadic marker before native entry", () => {
    const sum = lib.bind("ffi_variadic_sum_i32", {
      args: ["i32"],
      variadic: true,
      returns: "i32",
    });

    expect(() => sum(1)).toThrow(TypeError);
    expect(() => sum(2, 1, 2)).toThrow(TypeError);
    expect(() => sum(1, ["i32"], [1])).toThrow(TypeError);
    expect(() => FFI.varargs(["i32"], [])).toThrow(TypeError);
    expect(() => FFI.varargs("i32", [1])).toThrow(TypeError);
    expect(() =>
      lib.bind("ffi_variadic_sum_i32", {
        args: ["i32"],
        variadic: 1,
        returns: "i32",
      }),
    ).toThrow(TypeError);
  });

  test("bounds the combined fixed and variadic argument count", () => {
    const sum = lib.bind("ffi_variadic_sum_i32", {
      args: ["i32"],
      variadic: true,
      returns: "i32",
    });
    const types = [];
    const values = [];

    for (const unused of new Array(63)) {
      types.push("i32");
      values.push(1);
    }

    expect(sum(63, FFI.varargs(types, values))).toBe(63);
    types.push("i32");
    values.push(1);
    expect(() => sum(64, FFI.varargs(types, values))).toThrow(RangeError);
  });
});
