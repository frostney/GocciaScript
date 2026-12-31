describe("FFIType.prototype.at", () => {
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
  const makeNodes = lib.bind("ffi_make_nodes", { args: ["i32"], returns: "pointer" });
  const sumIds = lib.bind("ffi_sum_node_ids", { args: ["pointer"], returns: "i32" });
  const combine = lib.bind("ffi_combine_node", { args: ["pointer", "i32", "i32"], returns: "i32" });
  const free = lib.bind("ffi_free", { args: ["pointer"], returns: "void" });
  let nodes;

  beforeEach(() => {
    nodes = makeNodes(3);
  });
  afterEach(() => free(nodes));
  afterAll(() => lib.close());

  test("reads and writes the native memory through the fields", () => {
    const node = Node.at(nodes);
    expect(node.id).toBe(1);
    expect(node.point.x).toBe(0.5);
    expect(node.tag[0]).toBe(0xa0);
    expect(node.name.read("utf8string")).toBe("first");

    node.id = 40;
    expect(sumIds(nodes)).toBe(45);
    nodes.write("i32", 41);
    expect(node.id).toBe(41);

    node.point.y = 12;
    node.tag[3] = 9;
    node.point = Point.create({ x: 7, y: node.point.y });
    const copy = nodes.read(Node);
    expect(copy.point.x).toBe(7);
    expect(copy.point.y).toBe(12);
    expect(copy.tag[3]).toBe(9);
    expect(copy.id).toBe(41);
  });

  test("takes an index in elements of the type", () => {
    expect(Node.at(nodes, 2).id).toBe(3);
    expect(Node.at(nodes.offset(2 * Node.size), -1).id).toBe(2);
    expect(() => Node.at(nodes, "1")).toThrow(TypeError);
    expect(() => Node.at(nodes, 0.5)).toThrow(RangeError);
    expect(() => Node.at(nodes, -nodes.address)).toThrow(RangeError);
    expect(() => Node.at(nodes, -nodes.address)).toThrow("FFIType.at: index leads outside the address space");
  });

  test("walks a linked list", () => {
    const namesFrom = (pointer) => {
      if (pointer.isNull) return [];
      const { name, next } = Node.at(pointer);
      return [name.read("utf8string"), ...namesFrom(next)];
    };
    expect(namesFrom(nodes)).toEqual(["first", "zwölf", "third"]);
  });

  test("a view passes its address to C, and its bytes by value", () => {
    const second = Node.at(nodes, 1);
    expect(sumIds(second)).toBe(5);
    const addPoints = lib.bind("ffi_v2_add_points", { args: [Point, Point], returns: Point });
    expect(addPoints(second.point, Point.create({ x: 10 })).x).toBe(11.5);
  });

  test("a function field takes a handle, a function of C or null", () => {
    const node = Node.at(nodes);
    expect(node.combine(40, 2)).toBe(42);
    node.combine = Node.at(nodes, 1).combine;
    expect(combine(node, 6, 7)).toBe(42);
    node.combine = null;
    expect(node.combine).toBe(null);
    expect(combine(node, 6, 7)).toBe(-1);

    const handle = Binary.create((left, right) => left * 100 + right);
    try {
      node.combine = handle;
      expect(combine(node, 6, 7)).toBe(607);
      node.combine = null;
    } finally {
      handle.close();
    }
  });

  test("a view keeps no buffer, and says so", () => {
    const node = Node.at(nodes);
    expect(node.buffer).toBe(null);
    expect(node.size).toBe(Node.size);
    expect(FFI.metadata(node).buffer).toBe(null);
    expect(FFI.metadata(node.point).byteOffset).toBe(8);
    expect(FFI.metadata(node.tag).length).toBe(4);
    expect(() => structuredClone(node)).toThrow(DOMException);
  });

  test("copies between views and values both ways", () => {
    const value = Node.create({ id: 5, point: Node.at(nodes, 1).point });
    expect(value.point.x).toBe(1.5);
    Node.at(nodes).point = value.point;
    expect(Node.at(nodes).point.x).toBe(1.5);
    // The pointers a value took from native memory still belong to its library.
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const theirs = other.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(nodes);
    const Outer = FFI.struct({ node: Node });
    const outer = Outer.create({ node: Node.at(theirs) });
    expect(outer.node.name.read("utf8string")).toBe("first");
    other.close();
    expect(() => outer.node.name.read("utf8string")).toThrow(TypeError);
    expect(outer.node.id).toBe(1);
  });

  test("a refused value leaves the memory alone", () => {
    const node = Node.at(nodes);
    expect(() => { node.id = "7"; }).toThrow(TypeError);
    expect(() => { node.id = 2 ** 31; }).toThrow(RangeError);
    expect(node.id).toBe(1);
  });

  test("a view is refused once its library is closed", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const pointer = other.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(nodes);
    const node = Node.at(pointer);
    const { point, tag } = node;
    const holder = FFI.struct({ node: "pointer" }).create({ node });
    expect(holder.node.address).toBe(pointer.address);
    expect(point.x).toBe(0.5);
    other.close();
    expect(() => node.id).toThrow(TypeError);
    expect(() => { node.id = 9; }).toThrow(TypeError);
    expect(() => point.x).toThrow(TypeError);
    expect(() => tag[0]).toThrow(TypeError);
    expect(() => holder.node.address).toThrow(TypeError);
    expect(() => sumIds(node)).toThrow(TypeError);
    expect(() => FFI.metadata(node)).toThrow(TypeError);
    expect(() => Node.at(pointer)).toThrow(TypeError);
    expect(Node.at(nodes).id).toBe(1);
  });

  test("makes a function of a pointer to code", () => {
    const add = Binary.at(lib.symbol("add_i32"));
    expect(add(40, 2)).toBe(42);
    expect(Binary.at(lib.symbol("add_i32"), 0)).toBe(add);
    expect(() => Binary.at(lib.symbol("add_i32"), 1)).toThrow(TypeError);
    expect(() => Binary.at(FFI.nullptr)).toThrow(TypeError);
  });

  test("takes only an aggregate or callback type and an FFIPointer that is not null", () => {
    expect(() => FFI.nullable("utf8string").at(nodes)).toThrow(TypeError);
    expect(() => Point.at(FFI.nullptr)).toThrow(TypeError);
    expect(() => Point.at(null)).toThrow(TypeError);
    expect(() => Point.at(nodes.address)).toThrow(TypeError);
    expect(() => Point.at(new Uint8Array(16))).toThrow(TypeError);
    expect(() => Point.at.call({}, nodes)).toThrow(TypeError);
  });

  test("survives collections while the memory changes under it", () => {
    const node = Node.at(nodes);
    const { point } = node;
    for (const i of Array.from({ length: 20000 }, (_, index) => index)) {
      point.x = i;
      if (Point.at(nodes.offset(8)).x !== i) throw new Error("lost at " + i);
    }
    Goccia.gc();
    expect(node.point.x).toBe(19999);
  });
});
