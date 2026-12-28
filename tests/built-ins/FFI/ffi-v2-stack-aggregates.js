// Eight integers fill the argument registers of every platform, so the byte before the aggregate, the aggregate and
// the byte after it go on the stack. On ARM macOS a byte there takes one byte, and the aggregate after it still starts
// at a multiple of eight.
describe("FFI structs and unions of up to 16 bytes on the stack", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Bytes3 = FFI.struct({ first: "u8", second: "u8", third: "u8" });
  const Int1 = FFI.struct({ first: "i32" });
  const Int3 = FFI.struct({ first: "i32", second: "i32", third: "i32" });
  const Int3Union = FFI.union({ asInts: Int3, asBytes: FFI.array("u8", 12) });
  const PARTS = { first: 11, second: 12, third: 13 };
  const combine = ({ first, second, third }) => first * 1e4 + second * 100 + third;
  const REGISTERS = ["i32", "i32", "i32", "i32", "i32", "i32", "i32", "i32"];
  const SHAPES = [
    ["struct of three u8", "bytes3", Bytes3, PARTS, combine],
    ["struct of one i32", "int1", Int1, { first: 111213 }, (value) => value.first],
    ["struct of three i32", "int3", Int3, PARTS, combine],
    ["union of 12 bytes", "int3_union", Int3Union, { asInts: Int3.create(PARTS) }, (value) => combine(value.asInts)],
  ];

  afterAll(() => lib.close());

  test.each(SHAPES)("a C function reads a %s and the bytes beside it", (_, name, Type, fields) => {
    const spilled = lib.bind("ffi_v2_spilled_" + name, {
      args: [...REGISTERS, "u8", Type, "u8"],
      returns: "f64",
    });

    expect(spilled(1, 2, 3, 4, 5, 6, 7, 8, 9, Type.create(fields), 14)).toBe(911121314);
  });

  test.each(SHAPES)("a callback reads a %s and the bytes beside it", (_, name, Type, fields, read) => {
    const Spilled = FFI.callback({ args: [...REGISTERS, "u8", Type, "u8"], returns: "f64" });
    const call = lib.bind("ffi_v2_call_spilled_" + name + "_callback", { args: [Spilled], returns: "f64" });
    let registers = 0;

    const result = call((a, b, c, d, e, f, g, h, before, value, after) => {
      registers = a + b + c + d + e + f + g + h;
      return before * 1e8 + read(value) * 100 + after;
    });

    expect(registers).toBe(36);
    expect(result).toBe(911121314);
  });
});
