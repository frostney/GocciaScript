describe("FFIPointer.prototype.read", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Point = FFI.struct({ x: "f64", y: "f64" });
  const Tag = FFI.array("u8", 4);
  const Binary = FFI.callback({ args: ["i32", "i32"], returns: "i32" });
  const Node = FFI.struct({
    id: "i32",
    tag: Tag,
    point: Point,
    name: "pointer",
    next: "pointer",
    combine: Binary,
  });
  const allocateBytes = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" });
  const makeNodes = lib.bind("ffi_make_nodes", { args: ["i32"], returns: "pointer" });
  const getNames = lib.bind("ffi_get_names", { args: [], returns: "pointer" });
  const free = lib.bind("ffi_free", { args: ["pointer"], returns: "void" });

  afterAll(() => lib.close());

  test("reads each scalar type at the pointer", () => {
    // The bytes are 0, 1, 2, ... in memory, and every supported target is little-endian.
    const bytes = allocateBytes(64);
    try {
      expect(bytes.read("u8")).toBe(0);
      expect(bytes.read("i8", 5)).toBe(5);
      expect(bytes.read("u16")).toBe(0x0100);
      expect(bytes.read("i16", 1)).toBe(0x0302);
      expect(bytes.read("u32")).toBe(0x03020100);
      expect(bytes.read("i32", 1)).toBe(0x07060504);
      expect(bytes.read("bool")).toBe(false);
      expect(bytes.read("bool", 1)).toBe(true);
      expect(bytes.read("f32", 1)).toBe(new Float32Array(new Uint8Array([4, 5, 6, 7]).buffer)[0]);
      expect(bytes.read("f64", 1)).toBe(
        new Float64Array(new Uint8Array([8, 9, 10, 11, 12, 13, 14, 15]).buffer)[0],
      );
    } finally {
      free(bytes);
    }
  });

  test("counts the index in elements of the type, before the pointer too", () => {
    const bytes = allocateBytes(16);
    try {
      const middle = bytes.offset(8);
      expect(middle.read("u8", -1)).toBe(7);
      expect(middle.read("u16", -4)).toBe(0x0100);
      expect(middle.read("u8", 0)).toBe(8);
      expect(middle.read("u8", 1n)).toBe(9);
      expect(middle.read("u8", undefined)).toBe(8);
    } finally {
      free(bytes);
    }
  });

  test("copies a structure, a union and an array", () => {
    const Word = FFI.union({ whole: "u32", bytes: Tag });
    const nodes = makeNodes(2);
    let second;
    let tag;
    try {
      second = nodes.read(Node, 1);
      tag = nodes.offset(4).read(Tag);
      expect(nodes.offset(4).read(Word).bytes[0]).toBe(0xa0);
      nodes.write("i32", 77);
      expect(nodes.read(Node).id).toBe(77);
    } finally {
      free(nodes);
    }
    // Copies: they outlive the memory they were read from.
    expect(second.id).toBe(2);
    expect(second.tag[0]).toBe(0xa1);
    expect(second.point.x).toBe(1.5);
    expect(second.point.y).toBe(-1);
    expect(second.next.isNull).toBe(true);
    expect(second.buffer).toBeInstanceOf(ArrayBuffer);
    expect(tag[0]).toBe(0xa0);
  });

  test("reads the text at the pointer, and through an array of strings", () => {
    const names = getNames();
    expect([0, 1, 2].map((i) => names.read("pointer", i).read("utf8string"))).toEqual(["first", "zwölf", "third"]);
    expect(names.read("pointer", 3).isNull).toBe(true);
    expect(names.read("pointer").read("utf8string", 0)).toBe("first");
    expect(() => names.read("utf8string", 1)).toThrow(TypeError);
    const invalid = lib.bind("invalid_utf8", { args: [], returns: "pointer" })();
    expect(() => invalid.read("utf8string")).toThrow(TypeError);
  });

  test("reads a function pointer as a function, and a null one as null", () => {
    const nodes = makeNodes(3);
    try {
      const pointerSize = FFI.struct({ p: "pointer" }).size;
      const at = (node) => nodes.offset(node * Node.size + 24 + 2 * pointerSize);
      expect(at(0).read(Binary)(20, 22)).toBe(42);
      expect(at(1).read(Binary)(6, 7)).toBe(42);
      expect(at(2).read(Binary)).toBe(null);
    } finally {
      free(nodes);
    }
  });

  test("follows an out-parameter", () => {
    const find = lib.bind("ffi_find_node", { args: ["pointer", "i32", "pointer"], returns: "i32" });
    const Out = FFI.struct({ node: "pointer" });
    const nodes = makeNodes(3);
    try {
      const out = Out.create();
      expect(find(nodes, 3, out)).toBe(0);
      expect(out.node.read(Node).id).toBe(3);
      expect(find(nodes, 9, out)).toBe(1);
    } finally {
      free(nodes);
    }
  });

  test("refuses a null pointer", () => {
    expect(() => FFI.nullptr.read("i32")).toThrow(TypeError);
    expect(() => FFI.nullptr.read("i32", 100)).toThrow(TypeError);
  });

  test("refuses a type that memory does not hold", () => {
    const names = getNames();
    expect(() => names.read()).toThrow(TypeError);
    expect(() => names.read("void")).toThrow(TypeError);
    expect(() => names.read("int")).toThrow(TypeError);
    expect(() => names.read(FFI.nullable("utf8string"))).toThrow(TypeError);
  });

  test("refuses an index that is no integer or leads out of the address space", () => {
    const names = getNames();
    expect(() => names.read("u8", "1")).toThrow(TypeError);
    expect(() => names.read("u8", "1")).toThrow("FFIPointer.read: index must be a safe integer or a BigInt, got a string");
    expect(() => names.read("u8", null)).toThrow(TypeError);
    expect(() => names.read("u8", 0.5)).toThrow(RangeError);
    expect(() => names.read("u8", NaN)).toThrow(RangeError);
    expect(() => names.read("u8", 2 ** 53)).toThrow(RangeError);
    expect(() => names.read(Node, 2n ** 62n)).toThrow(RangeError);
    expect(() => names.read(Node, -(2n ** 62n))).toThrow(RangeError);
    expect(() => names.read("u8", -names.address - 1)).toThrow(RangeError);
    expect(() => names.read("u8", -names.address - 1)).toThrow("FFIPointer.read: index leads outside the address space");
  });

  test("a pointer written into a copy no longer belongs to the library that the others came from", () => {
    const Pointers = FFI.array("pointer", 2);
    const Four = FFI.struct({ first: Pointers, second: Pointers });
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const memory = allocateBytes(Four.size);
    try {
      const copy = other.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(memory).read(Four);
      copy.first[1] = null;
      const part = Four.create({ second: copy.first });
      const later = Four.create({ first: copy.second });
      other.close();
      expect(copy.first[1].isNull).toBe(true);
      expect(() => copy.first[0].address).toThrow(TypeError);
      expect(() => copy.second[0].address).toThrow(TypeError);
      expect(() => copy.second[1].address).toThrow(TypeError);
      expect(part.first[0].isNull).toBe(true);
      expect(part.first[1].isNull).toBe(true);
      expect(() => part.second[0].address).toThrow(TypeError);
      expect(part.second[1].isNull).toBe(true);
      expect(() => later.first[0].address).toThrow(TypeError);
      expect(() => later.first[1].address).toThrow(TypeError);
      expect(later.second[0].isNull).toBe(true);
    } finally {
      free(memory);
    }
  });

  test("reads deeply nested unions of pointers in one go", () => {
    const wide = (type, count) => FFI.union(Object.fromEntries(Array.from({ length: count }, (_, i) => ["f" + i, type])));
    const Deep = wide(wide(wide(FFI.array("pointer", 8192), 256), 256), 8);
    const memory = allocateBytes(Deep.size);
    try {
      expect(memory.read(Deep).f7.f255.f255[8191].address).toBe(memory.read("pointer", 8191).address);
    } finally {
      free(memory);
    }
  });

  test("refuses the pointers of a closed library, and those read through them", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const names = other.bind("ffi_get_names", { args: [], returns: "pointer" })();
    const first = names.read("pointer");
    const copy = names.read(FFI.struct({ first: "pointer" }));
    expect(first.read("utf8string")).toBe("first");
    other.close();
    expect(() => names.read("pointer")).toThrow(TypeError);
    expect(() => first.read("utf8string")).toThrow(TypeError);
    expect(() => copy.first.read("utf8string")).toThrow(TypeError);
  });

  test("requires an FFIPointer", () => {
    const { read } = Object.getPrototypeOf(FFI.nullptr);
    expect(() => read.call({}, "i32")).toThrow(TypeError);
    expect(() => read.call(undefined, "i32")).toThrow(TypeError);
  });
});
