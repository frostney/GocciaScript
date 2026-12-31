describe("FFIPointer.prototype.copyFrom", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const allocateBytes = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" });
  const free = lib.bind("ffi_free", { args: ["pointer"], returns: "void" });
  let memory;

  beforeEach(() => {
    memory = allocateBytes(32);
  });
  afterEach(() => free(memory));
  afterAll(() => lib.close());

  test("writes the bytes of a buffer, a view or a structure", () => {
    expect(memory.offset(4).copyFrom(new Uint8Array([90, 91, 92]).subarray(1))).toBe(undefined);
    expect(memory.read("u8", 3)).toBe(3);
    expect(memory.read("u8", 4)).toBe(91);
    expect(memory.read("u8", 5)).toBe(92);
    expect(memory.read("u8", 6)).toBe(6);

    memory.copyFrom(new Uint16Array([0xabcd]).buffer);
    expect(memory.read("u16")).toBe(0xabcd);

    const Pair = FFI.struct({ first: "u16", second: "u16" });
    memory.copyFrom(Pair.create({ first: 1, second: 2 }));
    expect(memory.read("u32")).toBe(0x00020001);

    memory.copyFrom(new Uint8Array([7, 8]).buffer.transferToImmutable());
    expect(memory.read("u16")).toBe(0x0807);

    const shared = new SharedArrayBuffer(2);
    new Uint8Array(shared).set([5, 6]);
    memory.copyFrom(shared);
    expect(memory.read("u16")).toBe(0x0605);

    memory.copyFrom(new DataView(new Uint8Array([1, 2, 3]).buffer, 1));
    expect(memory.read("u16")).toBe(0x0302);
  });

  test("writes text a script encoded, for C to read", () => {
    const length = lib.bind("string_length", { args: ["pointer"], returns: "i32" });
    memory.copyFrom(new TextEncoder().encode("zwölf\0"));
    expect(length(memory)).toBe(6);
    expect(memory.read("utf8string")).toBe("zwölf");
  });

  test("copies between two places in the same memory", () => {
    const Four = FFI.array("u8", 4);
    memory.offset(2).copyFrom(Four.at(memory));
    expect([...new Array(8)].map((unused, i) => memory.read("u8", i))).toEqual([0, 1, 0, 1, 2, 3, 6, 7]);
  });

  test("refuses what has no bytes", () => {
    expect(() => memory.copyFrom("text")).toThrow(TypeError);
    expect(() => memory.copyFrom([1])).toThrow(TypeError);
    expect(() => FFI.nullptr.copyFrom(new Uint8Array(1))).toThrow(TypeError);
    const detached = new Uint8Array(1);
    detached.buffer.transfer();
    expect(() => memory.copyFrom(detached.buffer)).toThrow(TypeError);
  });

  test("refuses a pointer of a closed library", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const theirs = other.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(memory);
    other.close();
    expect(() => theirs.copyFrom(new Uint8Array([99]))).toThrow(TypeError);
    expect(memory.read("u8")).toBe(0);
  });
});
