describe("FFIPointer.prototype.write", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const allocateBytes = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" });
  const free = lib.bind("ffi_free", { args: ["pointer"], returns: "void" });
  const Point = FFI.struct({ x: "f64", y: "f64" });
  const Binary = FFI.callback({ args: ["i32", "i32"], returns: "i32" });
  let memory;

  beforeEach(() => {
    memory = allocateBytes(64);
  });
  afterEach(() => free(memory));
  afterAll(() => lib.close());

  test("writes each scalar type and nothing beside it", () => {
    for (const [type, value] of [
      ["u8", 255],
      ["i8", -128],
      ["u16", 65535],
      ["i16", -32768],
      ["u32", 4294967295],
      ["i32", -2147483648],
      ["f32", 1.5],
      ["f64", 0.1],
      ["bool", true],
    ]) {
      expect(memory.write(type, value, 1)).toBe(undefined);
      expect(memory.read(type, 1)).toBe(value);
    }
    memory.write("u16", 0xbeef, 20);
    expect([39, 40, 41, 42].map((at) => memory.read("u8", at))).toEqual([39, 0xef, 0xbe, 42]);
  });

  test("copies a structure in", () => {
    const point = Point.create({ x: 3, y: 4 });
    memory.write(Point, point, 2);
    point.x = 9;
    expect(memory.read("f64", 4)).toBe(3);
    expect(memory.read("f64", 5)).toBe(4);
    expect(() => memory.write(Point, { x: 1, y: 2 })).toThrow(TypeError);
    expect(() => memory.write(Point, FFI.struct({ x: "f64", y: "f64" }).create())).toThrow(TypeError);
  });

  test("writes pointers, functions of C and null", () => {
    const getOperation = lib.bind("ffi_get_operation", { args: ["utf8string"], returns: Binary });
    memory.write("pointer", memory.offset(8));
    expect(memory.read("pointer").address).toBe(memory.address + 8);
    memory.write("pointer", null);
    expect(memory.read("pointer").isNull).toBe(true);
    memory.write(Binary, getOperation("add"));
    expect(memory.read(Binary)(40, 2)).toBe(42);
    memory.write(Binary, null);
    expect(memory.read(Binary)).toBe(null);
    expect(() => memory.write(Binary, () => 0)).toThrow(TypeError);
  });

  test("refuses a value the type cannot hold and leaves the memory alone", () => {
    expect(() => memory.write("i32", "5")).toThrow(TypeError);
    expect(() => memory.write("i32")).toThrow(TypeError);
    expect(() => memory.write("u8", 256)).toThrow(RangeError);
    expect(() => memory.write("i32", 1.5)).toThrow(RangeError);
    expect(() => memory.write("utf8string", "text")).toThrow(TypeError);
    expect(() => memory.write("void", undefined)).toThrow(TypeError);
    expect(memory.read("u32")).toBe(0x03020100);
    const index = -memory.address - 1;
    expect(() => memory.write("u8", 1, index)).toThrow(RangeError);
    expect(() => memory.write("u8", 1, index)).toThrow("FFIPointer.write: index leads outside the address space");
  });

  test("refuses a null pointer and a pointer of a closed library", () => {
    expect(() => FFI.nullptr.write("i32", 1)).toThrow(TypeError);
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const pointer = other.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(memory);
    pointer.write("u8", 200);
    other.close();
    expect(() => pointer.write("u8", 1)).toThrow(TypeError);
    expect(memory.read("u8")).toBe(200);
  });
});
