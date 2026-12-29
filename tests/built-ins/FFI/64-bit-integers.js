// The FFI has no i64 and u64 on 32-bit platforms.
const has64BitIntegers = FFI.struct({ pointer: "pointer" }).size === 8;

test.skipIf(has64BitIntegers)("i64 and u64 are refused on a 32-bit platform", () => {
  expect(() => FFI.struct({ value: "i64" })).toThrow(TypeError);
  expect(() => FFI.struct({ value: "u64" })).toThrow(TypeError);
});

describe.runIf(has64BitIntegers)("FFI i64 and u64", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const LOW = -(2n ** 63n);
  const HIGH = 2n ** 63n - 1n;
  const UNSIGNED_HIGH = 2n ** 64n - 1n;
  // Bound in the tests: a skipped describe still runs its body where i64 is refused.
  const bindIdentity = (type) => lib.bind("ffi_identity_" + type, { args: [type], returns: type });

  afterAll(() => lib.close());

  test("a result is a BigInt with every bit", () => {
    const signed = bindIdentity("i64");
    const unsigned = bindIdentity("u64");
    for (const value of [0n, 1n, -1n, 9007199254740993n, -9007199254740993n, LOW, HIGH]) {
      expect(signed(value)).toBe(value);
    }
    for (const value of [0n, 9007199254740993n, 2n ** 63n, UNSIGNED_HIGH]) expect(unsigned(value)).toBe(value);
    expect(typeof signed(5n)).toBe("bigint");
  });

  test("an argument may be a safe integer Number", () => {
    const signed = bindIdentity("i64");
    expect(signed(5)).toBe(5n);
    expect(signed(-0)).toBe(0n);
    expect(signed(Number.MAX_SAFE_INTEGER)).toBe(9007199254740991n);
    expect(signed(Number.MIN_SAFE_INTEGER)).toBe(-9007199254740991n);
    expect(bindIdentity("u64")(5)).toBe(5n);
  });

  test("a value that does not fit is a RangeError", () => {
    const signed = bindIdentity("i64");
    const unsigned = bindIdentity("u64");
    for (const wrong of [HIGH + 1n, LOW - 1n, 2n ** 64n, -(2n ** 64n), 2n ** 200n, 2 ** 53, -(2 ** 53), 1.5, NaN, Infinity]) {
      expect(() => signed(wrong)).toThrow(RangeError);
    }
    for (const wrong of [-1n, UNSIGNED_HIGH + 1n, 2n ** 200n, -1, 2 ** 53, 0.5]) {
      expect(() => unsigned(wrong)).toThrow(RangeError);
    }
  });

  test("another type of value is a TypeError", () => {
    for (const type of ["i64", "u64"]) {
      const identity = bindIdentity(type);
      for (const wrong of ["5", undefined, null, true, {}, Object(5n)]) expect(() => identity(wrong)).toThrow(TypeError);
    }
  });

  test("the error says what fits", () => {
    let message;
    try {
      bindIdentity("u64")(2n ** 64n);
    } catch (error) {
      message = error.message;
    }
    expect(message).toBe(
      "FFI function ffi_identity_u64: argument 1 (u64) must be a BigInt from 0 to 18446744073709551615 or a safe integer, got 18446744073709551616n",
    );
  });

  test("fields, elements and native memory hold BigInts", () => {
    const Sizes = FFI.array("u64", 2);
    const Row = FFI.struct({ id: "i64", sizes: Sizes });
    const row = Row.create({ id: 9007199254740993n, sizes: Sizes.create([UNSIGNED_HIGH, 7]) });
    expect(row.id).toBe(9007199254740993n);
    expect(row.sizes[0]).toBe(UNSIGNED_HIGH);
    expect(row.sizes[1]).toBe(7n);
    row.id = LOW;
    expect(new BigInt64Array(row.buffer)[0]).toBe(LOW);
    expect(() => { row.id = "1"; }).toThrow(TypeError);
    expect(row.id).toBe(LOW);

    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(32);
    try {
      expect(memory.read("u64")).toBe(0x0706050403020100n);
      memory.write("i64", -5n, 1);
      memory.write("u64", 6, 2);
      expect(memory.read("i64", 1)).toBe(-5n);
      expect(memory.read("u64", 1)).toBe(2n ** 64n - 5n);
      expect(memory.read("u64", 2n)).toBe(6n);
    } finally {
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
    }
  });

  test("callback arguments are BigInts, and the result may be either", () => {
    const Callback = FFI.callback({ args: ["i64", "u64"], returns: "i64" });
    const call = lib.bind("ffi_call_i64_callback", { args: [Callback, "i64", "u64"], returns: "i64" });
    const seen = [];
    const record = (...args) => {
      seen.push(...args);
      return HIGH;
    };
    expect(call(record, LOW, UNSIGNED_HIGH)).toBe(HIGH);
    expect(seen).toEqual([LOW, UNSIGNED_HIGH]);
    expect(call(() => 12, 0, 0)).toBe(12n);
    expect(() => call(() => 2n ** 63n, 0, 0)).toThrow(RangeError);
    expect(() => call(() => "12", 0, 0)).toThrow(TypeError);
  });

  test("variadic values keep every bit", () => {
    const last = lib.bind("ffi_variadic_last_u64", { args: ["i32"], variadic: true, returns: "u64" });
    expect(last(2, FFI.varargs(["u64", "u64"], [1, UNSIGNED_HIGH]))).toBe(UNSIGNED_HIGH);
  });
});
