/*---
description: structuredClone throws DataCloneError for FFI objects whatever their prototype, and clones ordinary data and prototype-only objects
features: [FFI, structuredClone]
---*/

const expectDataCloneError = (value, message) => {
  let error;
  try {
    structuredClone(value);
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
  expect(error.code).toBe(25);
  if (message !== undefined) expect(error.message).toBe(message);
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("structuredClone with FFI objects", () => {
  test("throws DataCloneError for an FFILibrary open, closed, or with changed prototype", () => {
    const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const prototype = Object.getPrototypeOf(lib);
    try {
      expectDataCloneError(lib, "FFILibrary object could not be cloned.");
      expectDataCloneError({ lib });

      Object.setPrototypeOf(lib, Object.prototype);
      expectDataCloneError(lib, "Object object could not be cloned.");

      Object.setPrototypeOf(lib, null);
      expectDataCloneError(lib, "Object object could not be cloned.");
    } finally {
      Object.setPrototypeOf(lib, prototype);
      lib.close();
    }
    expectDataCloneError(lib, "FFILibrary object could not be cloned.");
  });

  test("throws DataCloneError for FFIPointer values whatever their prototype", () => {
    expectDataCloneError(FFI.nullptr, "FFIPointer object could not be cloned.");

    const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    try {
      const symbolPointer = lib.symbol("add_i32");
      expectDataCloneError(symbolPointer, "FFIPointer object could not be cloned.");

      Object.setPrototypeOf(symbolPointer, Object.prototype);
      expectDataCloneError(symbolPointer, "Object object could not be cloned.");

      Object.setPrototypeOf(symbolPointer, null);
      expectDataCloneError(symbolPointer, "Object object could not be cloned.");
    } finally {
      lib.close();
    }
  });

  test("throws DataCloneError for FFIType descriptors whatever their prototype", () => {
    const structType = FFI.struct({ a: "i32" });
    const unionType = FFI.union({ a: "i32", b: "f32" });
    const arrayType = FFI.array("i32", 2);
    const callbackType = FFI.callback({ args: ["i32"], returns: "i32" });
    const nullableType = FFI.nullable("utf8string");

    expectDataCloneError(structType, "FFIType object could not be cloned.");
    expectDataCloneError(unionType, "FFIType object could not be cloned.");
    expectDataCloneError(arrayType, "FFIType object could not be cloned.");
    expectDataCloneError(callbackType, "FFIType object could not be cloned.");
    expectDataCloneError(nullableType, "FFIType object could not be cloned.");

    Object.setPrototypeOf(structType, null);
    expectDataCloneError(structType, "Object object could not be cloned.");

    Object.setPrototypeOf(arrayType, Object.prototype);
    expectDataCloneError(arrayType, "Object object could not be cloned.");
  });

  test("throws DataCloneError for FFIAggregate values including nested views and detached buffers", () => {
    const Point = FFI.struct({ a: "i32" });
    const Word = FFI.union({ asInt: "i32", asFloat: "f32" });
    const Pair = FFI.array("i32", 2);
    const Holder = FFI.struct({ point: Point });

    const point = Point.create({ a: 42 });
    const word = Word.create({ asInt: 7 });
    const pair = Pair.create([1, 2]);
    const holder = Holder.create({ point });
    const nestedPoint = holder.point;

    expectDataCloneError(point, "FFIAggregate object could not be cloned.");
    expectDataCloneError(word, "FFIAggregate object could not be cloned.");
    expectDataCloneError(pair, "FFIAggregate object could not be cloned.");
    expectDataCloneError(nestedPoint, "FFIAggregate object could not be cloned.");

    Object.setPrototypeOf(point, null);
    expectDataCloneError(point, "Object object could not be cloned.");

    // Detaching the backing buffer must still fail with DataCloneError rather than
    // invoking a field getter that throws TypeError.
    pair.buffer.transfer();
    expectDataCloneError(pair, "FFIAggregate object could not be cloned.");
  });

  test("throws DataCloneError for FFICallback handles open, closed, or with changed prototype", () => {
    const CallbackType = FFI.callback({ args: ["i32"], returns: "i32" });
    const callback = CallbackType.create((value) => value);
    try {
      expectDataCloneError(callback, "FFICallback object could not be cloned.");

      Object.setPrototypeOf(callback, Object.prototype);
      expectDataCloneError(callback, "Object object could not be cloned.");

      Object.setPrototypeOf(callback, null);
      expectDataCloneError(callback, "Object object could not be cloned.");
    } finally {
      callback.close();
    }
    expectDataCloneError(callback, "Object object could not be cloned.");
  });

  test("throws DataCloneError for FFIVarArgs markers whatever their prototype", () => {
    const varArgs = FFI.varargs(["i32"], [1]);
    expectDataCloneError(varArgs, "FFIVarArgs object could not be cloned.");

    Object.setPrototypeOf(varArgs, null);
    expectDataCloneError(varArgs, "Object object could not be cloned.");
  });

  test("clones FFI.metadata plain data objects and the FFI namespace object", () => {
    const Point = FFI.struct({ a: "i32" });
    const point = Point.create({ a: 42 });
    const metadata = FFI.metadata(point);
    const clonedMetadata = structuredClone(metadata);

    expect(Object.getPrototypeOf(clonedMetadata)).toBe(Object.prototype);
    expect(clonedMetadata.buffer instanceof ArrayBuffer).toBe(true);
    expect(clonedMetadata.buffer).not.toBe(metadata.buffer);
    expect(clonedMetadata.byteOffset).toBe(0);
    expect(clonedMetadata.size).toBe(4);
    expect(new Int32Array(clonedMetadata.buffer)[0]).toBe(42);

    expectPlainCopy(structuredClone(FFI), {});
  });

  test("clones ordinary objects that only inherit from FFI prototypes or instances", () => {
    const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
    const Point = FFI.struct({ a: "i32" });
    const point = Point.create({ a: 42 });
    const CallbackType = FFI.callback({ args: ["i32"], returns: "i32" });
    const callback = CallbackType.create((value) => value);
    const varArgs = FFI.varargs(["i32"], [1]);

    try {
      for (const source of [lib, FFI.nullptr, Point, point, callback, varArgs]) {
        const prototype = Object.getPrototypeOf(source);
        expectPlainCopy(structuredClone(Object.create(prototype)), {});
        expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, prototype)), { a: 1 });
        expectPlainCopy(structuredClone(Object.create(source)), {});
      }
    } finally {
      callback.close();
      lib.close();
    }
  });

  test("still clones an error carrying a host suggestion as an Error", () => {
    let denied;
    try {
      FFI.open("./nonexistent" + FFI.suffix);
    } catch (e) {
      denied = e;
    }
    const clone = structuredClone(denied);
    expect(clone instanceof Error).toBe(true);
    expect(clone.message).toBe(denied.message);
  });
});
