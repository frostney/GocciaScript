/*---
description: structuredClone throws DataCloneError for FFI objects whatever their prototype, and clones ordinary data and objects that only inherit from them
features: [FFI, structuredClone]
---*/

// Each FFI object holds native state under the internal key that brands it
// (ADR 0297), so HTML's StructuredSerializeInternal throws for it, whatever
// its prototype is now. FFI.metadata returns plain data, which clones.

const libraryPath = "./fixtures/ffi/libfixture" + FFI.suffix;

const expectDataCloneError = (value, message) => {
  expect(() => structuredClone(value)).toThrow(DOMException);
  expect(() => structuredClone(value)).toThrow(
    expect.objectContaining({ name: "DataCloneError", code: 25, message }),
  );
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

const withLibrary = (run) => {
  const lib = FFI.open(libraryPath);
  const prototype = Object.getPrototypeOf(lib);
  try {
    run(lib);
  } finally {
    Object.setPrototypeOf(lib, prototype);
    lib.close();
  }
};

const withCallback = (run) => {
  const callback = FFI.callback({ args: ["i32"], returns: "i32" }).create((value) => value);
  const prototype = Object.getPrototypeOf(callback);
  try {
    run(callback);
  } finally {
    Object.setPrototypeOf(callback, prototype);
    callback.close();
  }
};

describe("structuredClone with an FFI library", () => {
  test("an open library throws DataCloneError", () => {
    withLibrary((lib) => expectDataCloneError(lib, "FFILibrary object could not be cloned."));
  });

  test("a library inside an object throws DataCloneError", () => {
    withLibrary((lib) => expectDataCloneError({ lib }, "FFILibrary object could not be cloned."));
  });

  test("a library whose prototype was set to Object.prototype throws DataCloneError", () => {
    withLibrary((lib) => {
      expectDataCloneError(
        Object.setPrototypeOf(lib, Object.prototype),
        "Object object could not be cloned.",
      );
    });
  });

  test("a library whose prototype was set to null throws DataCloneError", () => {
    withLibrary((lib) => {
      expectDataCloneError(Object.setPrototypeOf(lib, null), "Object object could not be cloned.");
    });
  });

  test("a closed library throws DataCloneError", () => {
    const lib = FFI.open(libraryPath);
    lib.close();
    expectDataCloneError(lib, "FFILibrary object could not be cloned.");
  });
});

describe("structuredClone with an FFI pointer", () => {
  test("FFI.nullptr throws DataCloneError", () => {
    expectDataCloneError(FFI.nullptr, "FFIPointer object could not be cloned.");
  });

  test("a symbol's pointer throws DataCloneError", () => {
    withLibrary((lib) => {
      expectDataCloneError(lib.symbol("add_i32"), "FFIPointer object could not be cloned.");
    });
  });

  test("a pointer whose prototype was set to Object.prototype throws DataCloneError", () => {
    withLibrary((lib) => {
      expectDataCloneError(
        Object.setPrototypeOf(lib.symbol("add_i32"), Object.prototype),
        "Object object could not be cloned.",
      );
    });
  });

  test("a pointer whose prototype was set to null throws DataCloneError", () => {
    withLibrary((lib) => {
      expectDataCloneError(
        Object.setPrototypeOf(lib.symbol("add_i32"), null),
        "Object object could not be cloned.",
      );
    });
  });
});

describe("structuredClone with an FFI type", () => {
  test("a struct type throws DataCloneError", () => {
    expectDataCloneError(FFI.struct({ a: "i32" }), "FFIType object could not be cloned.");
  });

  test("a union type throws DataCloneError", () => {
    expectDataCloneError(FFI.union({ a: "i32", b: "f32" }), "FFIType object could not be cloned.");
  });

  test("an array type throws DataCloneError", () => {
    expectDataCloneError(FFI.array("i32", 2), "FFIType object could not be cloned.");
  });

  test("a callback type throws DataCloneError", () => {
    expectDataCloneError(
      FFI.callback({ args: ["i32"], returns: "i32" }),
      "FFIType object could not be cloned.",
    );
  });

  test("a nullable type throws DataCloneError", () => {
    expectDataCloneError(FFI.nullable("utf8string"), "FFIType object could not be cloned.");
  });

  test("a type whose prototype was set to Object.prototype throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(FFI.array("i32", 2), Object.prototype),
      "Object object could not be cloned.",
    );
  });

  test("a type whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(FFI.struct({ a: "i32" }), null),
      "Object object could not be cloned.",
    );
  });
});

describe("structuredClone with an FFI aggregate", () => {
  test("a struct value throws DataCloneError", () => {
    expectDataCloneError(
      FFI.struct({ a: "i32" }).create({ a: 42 }),
      "FFIAggregate object could not be cloned.",
    );
  });

  test("a union value throws DataCloneError", () => {
    expectDataCloneError(
      FFI.union({ asInt: "i32", asFloat: "f32" }).create({ asInt: 7 }),
      "FFIAggregate object could not be cloned.",
    );
  });

  test("an array value throws DataCloneError", () => {
    expectDataCloneError(FFI.array("i32", 2).create([1, 2]), "FFIAggregate object could not be cloned.");
  });

  test("a nested struct view throws DataCloneError", () => {
    const Point = FFI.struct({ a: "i32" });
    const holder = FFI.struct({ point: Point }).create({ point: Point.create({ a: 42 }) });
    expectDataCloneError(holder.point, "FFIAggregate object could not be cloned.");
  });

  test("a value whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(FFI.struct({ a: "i32" }).create({ a: 42 }), null),
      "Object object could not be cloned.",
    );
  });

  test("a value whose buffer was detached throws DataCloneError, not a field getter's TypeError", () => {
    const pair = FFI.array("i32", 2).create([1, 2]);
    pair.buffer.transfer();
    expectDataCloneError(pair, "FFIAggregate object could not be cloned.");
  });
});

describe("structuredClone with an FFI callback", () => {
  test("an open callback throws DataCloneError", () => {
    withCallback((callback) => {
      expectDataCloneError(callback, "FFICallback object could not be cloned.");
    });
  });

  test("a callback whose prototype was set to Object.prototype throws DataCloneError", () => {
    withCallback((callback) => {
      expectDataCloneError(
        Object.setPrototypeOf(callback, Object.prototype),
        "Object object could not be cloned.",
      );
    });
  });

  test("a callback whose prototype was set to null throws DataCloneError", () => {
    withCallback((callback) => {
      expectDataCloneError(Object.setPrototypeOf(callback, null), "Object object could not be cloned.");
    });
  });

  test("a closed callback throws DataCloneError", () => {
    const callback = FFI.callback({ args: ["i32"], returns: "i32" }).create((value) => value);
    callback.close();
    expectDataCloneError(callback, "FFICallback object could not be cloned.");
  });
});

describe("structuredClone with an FFI varargs marker", () => {
  test("a varargs marker throws DataCloneError", () => {
    expectDataCloneError(FFI.varargs(["i32"], [1]), "FFIVarArgs object could not be cloned.");
  });

  test("a varargs marker whose prototype was set to null throws DataCloneError", () => {
    expectDataCloneError(
      Object.setPrototypeOf(FFI.varargs(["i32"], [1]), null),
      "Object object could not be cloned.",
    );
  });
});

describe("structuredClone with FFI data that clones", () => {
  test("FFI.metadata's result clones as its data, with a copy of the buffer", () => {
    const metadata = FFI.metadata(FFI.struct({ a: "i32" }).create({ a: 42 }));
    const clone = structuredClone(metadata);
    expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
    expect(clone.buffer instanceof ArrayBuffer).toBe(true);
    expect(clone.buffer).not.toBe(metadata.buffer);
    expect(clone.byteOffset).toBe(0);
    expect(clone.size).toBe(4);
    expect(new Int32Array(clone.buffer)[0]).toBe(42);
  });

  test("the FFI namespace object clones as an empty object", () => {
    expectPlainCopy(structuredClone(FFI), {});
  });

  test("an error that carries a host suggestion still clones as an Error", () => {
    let denied;
    try {
      FFI.open("./nonexistent" + FFI.suffix);
    } catch (e) {
      denied = e;
    }
    expect(denied.name).toBe("PermissionDenied");
    const clone = structuredClone(denied);
    expect(clone instanceof Error).toBe(true);
    expect(clone.name).toBe("Error");
    expect(clone.message).toBe(denied.message);
  });
});

describe("structuredClone with an object that only inherits from an FFI object", () => {
  const kinds = [
    ["a library", (run) => withLibrary(run)],
    ["a pointer", (run) => run(FFI.nullptr)],
    ["a type", (run) => run(FFI.struct({ a: "i32" }))],
    ["an aggregate", (run) => run(FFI.struct({ a: "i32" }).create({ a: 42 }))],
    ["a callback", (run) => withCallback(run)],
    ["a varargs marker", (run) => run(FFI.varargs(["i32"], [1]))],
  ];

  for (const [kind, use] of kinds) {
    test(`Object.create of ${kind}'s prototype clones as an empty object`, () => {
      use((value) => {
        expectPlainCopy(structuredClone(Object.create(Object.getPrototypeOf(value))), {});
      });
    });

    test(`an object with its own data and ${kind}'s prototype clones as that data`, () => {
      use((value) => {
        expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, Object.getPrototypeOf(value))), {
          a: 1,
        });
      });
    });

    test(`an object whose prototype is ${kind} clones as an empty object`, () => {
      use((value) => {
        expectPlainCopy(structuredClone(Object.create(value)), {});
      });
    });
  }
});
