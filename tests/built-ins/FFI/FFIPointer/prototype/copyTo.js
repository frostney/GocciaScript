describe("FFIPointer.prototype.copyTo", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const allocateBytes = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" });
  const free = lib.bind("ffi_free", { args: ["pointer"], returns: "void" });
  let memory;

  beforeAll(() => {
    memory = allocateBytes(200000);
  });
  afterAll(() => {
    free(memory);
    lib.close();
  });

  test("fills a buffer or a typed array, whatever its length", () => {
    const bytes = new Uint8Array(200000);
    expect(memory.copyTo(bytes)).toBe(undefined);
    expect(bytes[255]).toBe(255);
    expect(bytes[199999]).toBe(199999 % 256);

    const buffer = new ArrayBuffer(4);
    memory.offset(2).copyTo(buffer);
    expect([...new Uint8Array(buffer)]).toEqual([2, 3, 4, 5]);

    memory.copyTo(new Uint8Array(0));

    const shared = new SharedArrayBuffer(3);
    memory.offset(7).copyTo(shared);
    expect([...new Uint8Array(shared)]).toEqual([7, 8, 9]);
  });

  test("fills only the bytes a view covers", () => {
    const bytes = new Uint8Array(8);
    memory.offset(16).copyTo(bytes.subarray(2, 5));
    expect([...bytes]).toEqual([0, 0, 16, 17, 18, 0, 0, 0]);
    const words = new Uint16Array(2);
    memory.copyTo(words);
    expect([...words]).toEqual([0x0100, 0x0302]);
    const view = new DataView(new ArrayBuffer(4), 1, 2);
    memory.offset(1).copyTo(view);
    expect([...new Uint8Array(view.buffer)]).toEqual([0, 1, 2, 0]);
  });

  test("fills a structure", () => {
    const Pair = FFI.struct({ first: "u16", second: "u16" });
    const pair = Pair.create();
    memory.copyTo(pair);
    expect(pair.second).toBe(0x0302);
  });

  test("pointers copied into a structure belong to the library they came from", () => {
    const open = () => FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const namesOf = (library) => library.bind("ffi_get_names", { args: [], returns: "pointer" })();
    const Names = FFI.struct({ count: "u32", first: FFI.struct({ text: "pointer" }) });
    const [closing, replaced] = [open(), open()];

    const copied = Names.create({ count: 9 });
    namesOf(closing).copyTo(copied.first);
    expect(copied.first.text.read("utf8string")).toBe("first");
    closing.close();
    expect(() => copied.first.text.read("utf8string")).toThrow(TypeError);
    expect(copied.count).toBe(9);

    // A pointer copied over one of a library that is closed.
    copied.first.text = replaced.symbol("add_i32");
    namesOf(lib).copyTo(copied.first);
    replaced.close();
    expect(copied.first.text.read("utf8string")).toBe("first");
  });

  test("refuses what has no bytes to fill", () => {
    expect(() => memory.copyTo()).toThrow(TypeError);
    expect(() => memory.copyTo(null)).toThrow(TypeError);
    expect(() => memory.copyTo([1, 2, 3])).toThrow(TypeError);
    expect(() => memory.copyTo(memory)).toThrow(TypeError);
    const detached = new Uint8Array(4);
    detached.buffer.transfer();
    expect(() => memory.copyTo(detached)).toThrow(TypeError);
    expect(() => memory.copyTo(detached.buffer)).toThrow(TypeError);
    expect(() => FFI.nullptr.copyTo(new Uint8Array(4))).toThrow(TypeError);
  });

  test("refuses to fill an immutable buffer", () => {
    const immutable = new Uint8Array([1, 2, 3]).buffer.transferToImmutable();
    expect(() => memory.copyTo(immutable)).toThrow(TypeError);
    expect(() => memory.copyTo(new Uint8Array(immutable))).toThrow(TypeError);
    expect([...new Uint8Array(immutable)]).toEqual([1, 2, 3]);
  });

  test("refuses a pointer of a closed library", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const names = other.bind("ffi_get_names", { args: [], returns: "pointer" })();
    other.close();
    expect(() => names.copyTo(new Uint8Array(4))).toThrow(TypeError);
  });
});
