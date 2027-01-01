describe("FFI function pointers", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  const Binary = FFI.callback({ args: ["i32", "i32"], returns: "i32" });
  const Describe = FFI.callback({ args: [], returns: "utf8string" });
  const Point = FFI.struct({ x: "f64", y: "f64" });
  const AddPoints = FFI.callback({ args: [Point, Point], returns: Point });
  const Operations = FFI.struct({
    version: "i32",
    add: Binary,
    multiply: Binary,
    describe: Describe,
    addPoints: AddPoints,
    missing: Binary,
  });
  const getOperation = lib.bind("ffi_get_operation", { args: ["utf8string"], returns: Binary });
  const apply = lib.bind("ffi_apply_operation", { args: [Binary, "i32", "i32"], returns: "i32" });

  afterAll(() => lib.close());

  test("a function pointer C returns is a function, and a null one null", () => {
    const add = getOperation("add");
    expect(typeof add).toBe("function");
    expect(add(40, 2)).toBe(42);
    expect(getOperation("multiply")(6, 7)).toBe(42);
    expect(getOperation("divide")).toBe(null);
  });

  test("it is a function with a length, an address and Function's methods", () => {
    const add = getOperation("add");
    expect(add).toBeInstanceOf(Function);
    expect(add.length).toBe(2);
    expect(add.name).toBe("");
    expect(add.call(null, 1, 2)).toBe(3);
    expect(add.bind(null, 40)(2)).toBe(42);
    expect([1, 2, 3].map((value) => add(value, 1))).toEqual([2, 3, 4]);
    const Holder = FFI.struct({ pointer: "pointer" });
    expect(Holder.create({ pointer: add }).pointer.address).toBe(add.address);
    const { get } = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(add), "address");
    expect(() => get.call(() => 0)).toThrow(TypeError);
    expect(() => get.call(lib.bind("add_i32", { args: ["i32", "i32"], returns: "i32" }))).toThrow(TypeError);
  });

  test("the same pointer gives the same function", () => {
    expect(getOperation("add")).toBe(getOperation("add"));
    expect(getOperation("add")).not.toBe(getOperation("multiply"));
    const Other = FFI.callback({ args: ["i32", "i32"], returns: "u32" });
    const asOther = Other.at(lib.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" })(getOperation("add")));
    expect(asOther).not.toBe(getOperation("add"));
    expect(asOther(-1, 0)).toBe(4294967295);
  });

  test("calls through a table of functions behind a pointer", () => {
    const table = Operations.at(lib.bind("ffi_get_operations", { args: [], returns: "pointer" })());
    expect(table.version).toBe(3);
    expect(table.add(40, 2)).toBe(42);
    expect(table.multiply(6, 7)).toBe(42);
    expect(table.describe()).toBe("integer operations");
    expect(table.addPoints(Point.create({ x: 1, y: 2 }), Point.create({ x: 3, y: 4 })).y).toBe(6);
    expect(table.missing).toBe(null);
    expect(table.add).toBe(getOperation("add"));
  });

  test("calls through a table C returns by value", () => {
    const table = lib.bind("ffi_copy_operations", { args: [], returns: Operations })();
    expect(table.add(40, 2)).toBe(42);
    expect(table.missing).toBe(null);
  });

  test("checks the arguments as a bound function does", () => {
    const add = getOperation("add");
    expect(() => add(1)).toThrow(TypeError);
    expect(() => add(1, "2")).toThrow(TypeError);
    expect(() => add(1, 2 ** 31)).toThrow(RangeError);
  });

  test("goes back to C as itself, where its own type or a pointer is expected", () => {
    expect(apply(getOperation("add"), 40, 2)).toBe(42);
    const isNull = lib.bind("is_null", { args: ["pointer"], returns: "i32" });
    expect(isNull(getOperation("add"))).toBe(0);
    const identity = lib.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" });
    expect(identity(getOperation("add")).address).toBe(getOperation("add").address);
    const sameOperation = lib.bind("ffi_identity_pointer", { args: [Binary], returns: Binary });
    expect(sameOperation(getOperation("add"))).toBe(getOperation("add"));
    // A function of another type is a JavaScript function like any other.
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const call = lib.bind("ffi_v2_call_i32_callback", { args: [Unary, "i32"], returns: "i32" });
    expect(call(Unary.at(lib.symbol("negate_i32")), 5)).toBe(-5);
    expect(() => call(getOperation("add"), 5)).toThrow(TypeError);
  });

  test("a callback receives one as an argument, with a structure C owns", () => {
    const Node = FFI.struct({ id: "i32", tag: FFI.array("u8", 4), point: Point });
    const Visit = FFI.callback({ args: [Binary, "pointer"], returns: "i32" });
    const visit = lib.bind("ffi_visit", { args: [Visit, "pointer"], returns: "i32" });
    const nodes = lib.bind("ffi_make_nodes", { args: ["i32"], returns: "pointer" })(3);
    try {
      expect(visit((operation, node) => operation(Node.at(node).id, 41), nodes)).toBe(42);
      const third = nodes.offset(2 * lib.bind("ffi_node_size", { args: [], returns: "i32" })());
      expect(visit((operation, node) => (operation === null ? Node.at(node).id : -1), third)).toBe(3);
    } finally {
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(nodes);
    }
  });

  test("a callback returns one", () => {
    const Choose = FFI.callback({ args: ["i32"], returns: Binary });
    const handle = Choose.create((which) => getOperation(which === 0 ? "add" : "multiply"));
    try {
      const choose = FFI.struct({ choose: Choose }).create({ choose: handle }).choose;
      expect(choose(0)(40, 2)).toBe(42);
      expect(choose(1)(6, 7)).toBe(42);
    } finally {
      handle.close();
    }
  });

  test("script fills in a table for C to call through", () => {
    const run = lib.bind("ffi_run_operations", { args: ["pointer", "i32"], returns: "i32" });
    const mine = Binary.create((left, right) => left * 10 + right);
    try {
      expect(run(Operations.create({ add: getOperation("add"), multiply: mine }), 4)).toBe(52);
    } finally {
      mine.close();
    }
    expect(() => Operations.create({ add: () => 0 })).toThrow(TypeError);
    expect(() => Operations.create({ describe: getOperation("add") })).toThrow(TypeError);
  });

  test("a handle read back from a field is callable until it closes", () => {
    const Holder = FFI.struct({ operation: Binary });
    const handle = Binary.create((left, right) => left - right);
    const holder = Holder.create({ operation: handle });
    const { operation } = holder;
    try {
      expect(operation(44, 2)).toBe(42);
      const untyped = Binary.at(FFI.struct({ p: "pointer" }).create({ p: handle }).p);
      expect(untyped(44, 2)).toBe(42);
      expect(() => untyped(1, "x")).toThrow(TypeError);
    } finally {
      handle.close();
    }
    expect(() => operation(1, 2)).toThrow(TypeError);
    expect(() => apply(operation, 1, 2)).toThrow(TypeError);
    expect(() => Holder.create({ operation })).toThrow(TypeError);
  });

  test("a callback's code that C hands back is callable until the callback closes", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const Large = FFI.struct({ a: "f64", b: "f64", c: "f64" });
    const MakeLarge = FFI.callback({ args: [], returns: Large });
    const throughC = lib.bind("ffi_identity_pointer", { args: [Unary], returns: Unary });
    const asPointer = lib.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" });

    const handle = Unary.create((value) => value + 1);
    try {
      const back = throughC(handle);
      const untyped = Unary.at(asPointer(handle));
      expect(back(41)).toBe(42);
      expect(untyped(41)).toBe(42);
      handle.close();
      // A callback of another shape can get the same code now, and must not be called as this one.
      const other = MakeLarge.create(() => Large.create());
      try {
        expect(() => back(1)).toThrow(TypeError);
        expect(() => untyped(1)).toThrow(TypeError);
      } finally {
        other.close();
      }
    } finally {
      handle.close();
    }

    // A callback that lives for one call.
    const escaped = throughC((value) => value);
    const next = throughC((value) => value);
    expect(next).not.toBe(escaped);
    expect(() => escaped(1)).toThrow(TypeError);
    expect(() => next(1)).toThrow(TypeError);
    // An address C kept after the callback closed.
    const kept = FFI.struct({ p: "pointer" }).create({ p: null });
    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(8);
    const closing = Unary.create((value) => value);
    try {
      memory.write(Unary, closing);
    } finally {
      closing.close();
    }
    memory.copyTo(kept);
    lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
    expect(() => Unary.at(kept.p)(1)).toThrow(TypeError);
    // The pointer itself can still go back to C.
    expect(asPointer(kept.p).address).toBe(kept.p.address);
  });

  test("a callback's code taken before the callback closes never leads to the next callback", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const Large = FFI.struct({ a: "f64", b: "f64", c: "f64" });
    const MakeLarge = FFI.callback({ args: [], returns: Large });
    const Holder = FFI.struct({ operation: Unary, p: "pointer" });
    const asPointer = lib.bind("ffi_identity_pointer", { args: ["pointer"], returns: "pointer" });
    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(16);
    // The next callback gets the code of the one that closed, before any of these is called for the first time.
    const taken = (create) => {
      const handle = Unary.create((value) => value + 1);
      let copies;
      try {
        memory.write(Unary, handle);
        memory.write("pointer", handle, 1);
        const filled = Holder.create();
        memory.copyTo(filled);
        copies = [memory.read(Holder), filled, Holder.create({ operation: memory.read(Unary), p: asPointer(handle) })];
      } finally {
        handle.close();
      }
      const next = create();
      try {
        copies.forEach((copy) => {
          expect(() => copy.operation(1)).toThrow(TypeError);
          expect(() => Unary.at(copy.p)(1)).toThrow(TypeError);
        });
        return memory.read(Unary);
      } finally {
        next.close();
      }
    };
    try {
      taken(() => Unary.create((value) => value * 100));
      // What C itself kept now leads to a callback of another type.
      const other = taken(() => MakeLarge.create(() => Large.create()));
      expect(() => other(1)).toThrow(TypeError);
      expect(() => other(1)).toThrow("closed, of another type");
    } finally {
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
    }
  });

  test("a copied callback's code belongs to that callback wherever it lies in the type", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const Nested = FFI.struct({
      id: "i32",
      inner: FFI.struct({ small: "i8", operation: Unary, last: "i8" }),
      list: FFI.array(FFI.struct({ small: "i16", p: "pointer" }), 2),
      either: FFI.union({ number: "u8", second: FFI.struct({ x: "f64", operation: Unary }) }),
    });
    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(Nested.size);
    try {
      const view = Nested.at(memory);
      const handle = Unary.create((value) => value + 1);
      let copy, parts;
      try {
        view.inner.operation = handle;
        view.list[0].p = null;
        view.list[1].p = handle;
        view.either.second.operation = handle;
        copy = memory.read(Nested);
        parts = Nested.create();
        parts.inner = view.inner;
        parts.list = view.list;
        parts.either = view.either;
        [copy, parts].forEach((value) => {
          expect(value.inner.operation(41)).toBe(42);
          expect(Unary.at(value.list[1].p)(41)).toBe(42);
          expect(value.either.second.operation(41)).toBe(42);
          expect(value.list[0].p.isNull).toBe(true);
        });
      } finally {
        handle.close();
      }
      // The next callback gets the code of the one that closed.
      const next = Unary.create((value) => value * 100);
      try {
        [copy, parts].forEach((value) => {
          expect(() => value.inner.operation(1)).toThrow(TypeError);
          expect(() => Unary.at(value.list[1].p)(1)).toThrow(TypeError);
          expect(() => value.either.second.operation(1)).toThrow(TypeError);
        });
      } finally {
        next.close();
      }
    } finally {
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
    }
  });

  test("a callback's code copied through a union's other member belongs to that callback", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const Raw = FFI.struct({ bytes: FFI.array("u8", FFI.struct({ p: "pointer" }).size) });
    const Either = FFI.struct({ id: "i32", value: FFI.union({ raw: Raw, operation: Unary }) });
    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(Raw.size);
    try {
      const copied = Either.create();
      const assigned = Either.create();
      const read = Either.create();
      const later = Either.create();
      let raw;
      const handle = Unary.create((value) => value + 1);
      try {
        memory.write(Unary, handle);
        memory.copyTo(copied.value.raw);
        assigned.value.raw = Raw.at(memory);
        raw = memory.read(Raw);
        read.value.raw = raw;
        [copied, assigned, read].forEach(({ value }) => expect(value.operation(41)).toBe(42));
      } finally {
        handle.close();
      }
      // The next callback gets the code of the one that closed.
      const next = Unary.create((value) => value * 100);
      try {
        later.value.raw = raw;
        [copied, assigned, read, later].forEach(({ value }) => {
          expect(() => value.operation(1)).toThrow(TypeError);
        });
      } finally {
        next.close();
      }
    } finally {
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
    }
  });

  test("a field whose bytes were replaced belongs to the callback it leads to now", () => {
    const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
    const Holder = FFI.struct({ operation: Unary, p: "pointer" });
    const setBytes = (target, source) => new Uint8Array(target.buffer).set(new Uint8Array(source.buffer));
    const first = Unary.create(() => 1);
    const second = Unary.create(() => 2);
    try {
      const holder = Holder.create({ operation: first, p: first });
      setBytes(holder, Holder.create({ operation: second, p: second }));
      const { operation, p } = holder;
      expect(operation(0)).toBe(2);
      expect(Unary.at(p)(0)).toBe(2);
      second.close();
      const next = Unary.create(() => 3);
      try {
        expect(() => operation(0)).toThrow(TypeError);
        expect(() => p.address).toThrow(TypeError);
      } finally {
        next.close();
      }
      // A function of C in the place of a callback stays callable when that closes.
      const negate = Unary.at(lib.symbol("negate_i32"));
      const replaced = Holder.create({ operation: first, p: first });
      setBytes(replaced, Holder.create({ operation: negate, p: negate }));
      first.close();
      expect(replaced.operation(5)).toBe(-5);
      expect(Unary.at(replaced.p)(5)).toBe(-5);
    } finally {
      first.close();
      second.close();
    }
  });

  test("a callback returns one, or a view of native memory, as a pointer", () => {
    const Same = FFI.callback({ args: [Binary], returns: "pointer" });
    const View = FFI.callback({ args: ["pointer"], returns: "pointer" });
    const nodes = lib.bind("ffi_make_nodes", { args: ["i32"], returns: "pointer" })(1);
    const same = Same.create((operation) => operation);
    const view = View.create((node) => Point.at(node.offset(8)));
    const local = View.create(() => Point.create());
    try {
      const calls = FFI.struct({ same: Same, view: View, local: View }).create({ same, view, local });
      expect(calls.same(getOperation("add")).address).toBe(getOperation("add").address);
      expect(calls.view(nodes).address).toBe(nodes.address + 8);
      expect(() => calls.local(nodes)).toThrow(TypeError);
    } finally {
      same.close();
      view.close();
      local.close();
      lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(nodes);
    }
  });

  test("a callback may close the library a function pointer came from", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const Apply = FFI.callback({ args: [Binary, "i32", "i32"], returns: "i32" });
    const applyPointer = Apply.at(other.symbol("ffi_apply_operation"));
    expect(applyPointer((left, right) => {
      other.close();
      return left + right;
    }, 40, 2)).toBe(42);
    expect(() => applyPointer(getOperation("add"), 1, 2)).toThrow(TypeError);
  });

  test("an error a callback throws passes through the function pointer that led to it", () => {
    const handle = Binary.create(() => {
      throw new RangeError("from script");
    });
    try {
      const { operation } = FFI.struct({ operation: Binary }).create({ operation: handle });
      expect(() => operation(1, 2)).toThrow("from script");
    } finally {
      handle.close();
    }
  });

  test("is refused once its library is closed", () => {
    const other = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const add = other.bind("ffi_get_operation", { args: ["utf8string"], returns: Binary })("add");
    const table = Operations.at(other.bind("ffi_get_operations", { args: [], returns: "pointer" })());
    const { multiply } = table;
    expect(add(1, 2)).toBe(3);
    other.close();
    expect(() => add(1, 2)).toThrow(TypeError);
    expect(() => multiply(1, 2)).toThrow(TypeError);
    expect(() => table.add).toThrow(TypeError);
    expect(() => add.address).toThrow(TypeError);
    expect(() => apply(add, 1, 2)).toThrow(TypeError);
    // So is what C gave a callback as an argument.
    const third = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const nodes = lib.bind("ffi_make_nodes", { args: ["i32"], returns: "pointer" })(1);
    const Visit = FFI.callback({ args: [Binary, "pointer"], returns: "i32" });
    let operation;
    let node;
    third.bind("ffi_visit", { args: [Visit, "pointer"], returns: "i32" })((first, second) => {
      operation = first;
      node = second;
      return 0;
    }, nodes);
    expect(operation(40, 2)).toBe(42);
    expect(node.read("i32")).toBe(1);
    third.close();
    expect(() => operation(40, 2)).toThrow(TypeError);
    expect(() => node.read("i32")).toThrow(TypeError);
    // And a structure C passed by value, which holds a pointer.
    const fourth = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const VisitBox = FFI.callback({ args: [Binary, FFI.struct({ p: "pointer" })], returns: "i32" });
    let box;
    fourth.bind("ffi_visit", { args: [VisitBox, "pointer"], returns: "i32" })((_, second) => {
      box = second;
      return 0;
    }, nodes);
    expect(box.p.address).toBe(nodes.address);
    fourth.close();
    expect(() => box.p.address).toThrow(TypeError);
    lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(nodes);
    // The same code through a library that is open.
    expect(getOperation("add")(1, 2)).toBe(3);
  });

  test("keeps many function pointers apart", () => {
    const memory = lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })(4096);
    const functions = Array.from({ length: 200 }, (_, i) => Binary.at(memory.offset(i * 16)));
    Goccia.gc();
    functions.forEach((each, i) => {
      expect(each.address).toBe(memory.address + i * 16);
      expect(Binary.at(memory.offset(i * 16))).toBe(each);
    });
    lib.bind("ffi_free", { args: ["pointer"], returns: "void" })(memory);
  });
});
