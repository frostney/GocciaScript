describe("FFIPointer.prototype.offset", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);

  test("returns a pointer that many bytes on", () => {
    const names = lib.bind("ffi_get_names", { args: [], returns: "pointer" })();
    expect(names.offset(8).address).toBe(names.address + 8);
    expect(names.offset(-8).address).toBe(names.address - 8);
    expect(names.offset(8n).address).toBe(names.address + 8);
    expect(names.offset(0)).not.toBe(names);
    expect(names.offset(-names.address).isNull).toBe(true);
  });

  test("refuses what is no whole number of bytes, or leads out of the address space", () => {
    const names = lib.bind("ffi_get_names", { args: [], returns: "pointer" })();
    expect(() => names.offset("8")).toThrow(TypeError);
    expect(() => names.offset(0.5)).toThrow(RangeError);
    expect(() => names.offset(-names.address - 1)).toThrow(RangeError);
    const highest = lib.bind("ffi_get_highest_pointer", { args: [], returns: "pointer" })();
    expect(() => highest.offset(1)).toThrow(RangeError);
    expect(() => highest.offset(1)).toThrow("FFIPointer.offset: bytes leads outside the address space");
    expect(() => FFI.nullptr.offset(8)).toThrow(TypeError);
  });

  test("the new pointer closes with the library", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const names = other.bind("ffi_get_names", { args: [], returns: "pointer" })();
    const second = names.offset(8);
    other.close();
    expect(() => second.address).toThrow(TypeError);
    expect(() => names.offset(8)).toThrow(TypeError);
  });

  test("a pointer no Number holds exactly keeps its address", () => {
    const highest = lib.bind("ffi_get_highest_pointer", { args: [], returns: "pointer" })();
    const isHighest = lib.bind("ffi_is_highest_pointer", { args: ["pointer"], returns: "i32" });
    expect(isHighest(highest)).toBe(1);
    expect(isHighest(highest.offset(-1))).toBe(0);
    expect(isHighest(highest.offset(-1).offset(1))).toBe(1);
    const Holder = FFI.struct({ pointer: "pointer" });
    expect(isHighest(Holder.create({ pointer: highest }).pointer)).toBe(1);
  });
});
