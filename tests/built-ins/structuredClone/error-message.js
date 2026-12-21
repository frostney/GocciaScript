/*---
description: structuredClone takes an error's message from its own property descriptor, ToString of a data property's value, and reads no accessor
features: [structuredClone]
---*/

// HTML StructuredSerializeInternal, for a value with an [[ErrorData]] slot: after the name, the message is
// undefined unless value.[[GetOwnProperty]]("message") is a data descriptor, and ToString of its value otherwise.

const ownMessage = (error) => Object.getOwnPropertyDescriptor(error, "message");

describe("an accessor message", () => {
  test("is not called, and the clone has no own message", () => {
    const original = new Error("original");
    let calls = 0;
    Object.defineProperty(original, "message", { get() { calls++; return "from the getter"; } });

    const clone = structuredClone(original);

    expect(calls).toBe(0);
    expect(ownMessage(clone)).toBe(undefined);
    expect(clone.message).toBe("");
  });

  test("with only a setter gives a clone without an own message", () => {
    const original = new Error("original");
    let written = 0;
    Object.defineProperty(original, "message", { set(value) { written++; } });

    const clone = structuredClone(original);

    expect(written).toBe(0);
    expect(ownMessage(clone)).toBe(undefined);
  });

  test("on a TypeError is not called either", () => {
    const original = new TypeError("original");
    let calls = 0;
    Object.defineProperty(original, "message", { get() { calls++; return "from the getter"; } });

    const clone = structuredClone(original);

    expect(calls).toBe(0);
    expect(clone instanceof TypeError).toBe(true);
    expect(ownMessage(clone)).toBe(undefined);
  });

  test("an instance of a class that extends Error defines on itself is not called", () => {
    let calls = 0;
    class Lazy extends Error {
      constructor() {
        super("original");
        Object.defineProperty(this, "message", { get() { calls++; return "from the getter"; } });
      }
    }
    const original = new Lazy();
    calls = 0;

    const clone = structuredClone(original);

    expect(calls).toBe(0);
    expect(ownMessage(clone)).toBe(undefined);
  });

  test("is not called for an error held in an array or as a cause", () => {
    const inner = new Error("original");
    let calls = 0;
    Object.defineProperty(inner, "message", { get() { calls++; return "from the getter"; } });

    const clone = structuredClone([inner, new Error("outer", { cause: inner })]);

    expect(calls).toBe(0);
    expect(ownMessage(clone[0])).toBe(undefined);
    expect(clone[1].cause).toBe(clone[0]);
  });
});

describe("no own message", () => {
  test("a message the prototype holds as data is not copied", () => {
    class Described extends Error {}
    Described.prototype.message = "from the prototype";
    const original = new Described();

    const clone = structuredClone(original);

    expect(original.message).toBe("from the prototype");
    expect(ownMessage(clone)).toBe(undefined);
    expect(clone.message).toBe("");
  });

  test("a getter the prototype holds is not called", () => {
    let calls = 0;
    class Computed extends Error {
      get message() { calls++; return "from the prototype"; }
    }
    const original = new Computed();

    const clone = structuredClone(original);

    expect(Object.hasOwn(original, "message")).toBe(false);
    expect(calls).toBe(0);
    expect(ownMessage(clone)).toBe(undefined);
  });
});

describe("a data property message", () => {
  test("that is a Symbol throws a TypeError", () => {
    const original = new Error();
    original.message = Symbol("description");

    expect(() => structuredClone(original)).toThrow(TypeError);
  });

  test("that is a Symbol on a TypeError throws a TypeError", () => {
    const original = new TypeError("original");
    original.message = Symbol("description");

    expect(() => structuredClone(original)).toThrow(TypeError);
  });

  test("that is a Symbol on an instance of a class that extends Error throws a TypeError", () => {
    class Tagged extends Error {
      constructor() {
        super();
        this.message = Symbol("description");
      }
    }
    const original = new Tagged();

    expect(() => structuredClone(original)).toThrow(TypeError);
  });

  test("that is a Symbol throws for an error nested in an object", () => {
    const inner = new Error();
    inner.message = Symbol("description");

    expect(() => structuredClone({ inner })).toThrow(TypeError);
  });

  test("that is an object is converted by its toString, called once", () => {
    const original = new Error("original");
    const calls = [];
    original.message = {
      toString() { calls.push("toString"); return "converted"; },
      valueOf() { calls.push("valueOf"); return "from valueOf"; },
    };

    const clone = structuredClone(original);

    expect(clone.message).toBe("converted");
    expect(calls).toEqual(["toString"]);
  });

  test("whose toString throws lets the throw propagate", () => {
    const original = new Error("original");
    original.message = { toString() { throw new RangeError("from toString"); } };

    expect(() => structuredClone(original)).toThrow(RangeError);
  });

  test("whose toString returns an object is converted by its valueOf", () => {
    const original = new Error("original");
    original.message = { toString() { return {}; }, valueOf() { return 7; } };

    expect(structuredClone(original).message).toBe("7");
  });

  test("whose valueOf throws after toString returned an object lets the throw propagate", () => {
    const original = new Error("original");
    original.message = { toString() { return {}; }, valueOf() { throw new RangeError("from valueOf"); } };

    expect(() => structuredClone(original)).toThrow(RangeError);
  });

  test("whose Symbol.toPrimitive returns a Symbol throws a TypeError", () => {
    const original = new Error("original");
    original.message = { [Symbol.toPrimitive]() { return Symbol("description"); } };

    expect(() => structuredClone(original)).toThrow(TypeError);
  });

  test("holding undefined clones as the string undefined", () => {
    const original = new Error("original");
    original.message = undefined;

    expect(ownMessage(structuredClone(original)).value).toBe("undefined");
  });

  test("holding a number clones as its decimal string", () => {
    const original = new Error("original");
    original.message = 42;

    expect(ownMessage(structuredClone(original)).value).toBe("42");
  });

  test("holding null clones as the string null", () => {
    const original = new Error("original");
    original.message = null;

    expect(ownMessage(structuredClone(original)).value).toBe("null");
  });

  test("that is neither writable, enumerable nor configurable clones as a writable, configurable one", () => {
    const original = new Error("original");
    Object.defineProperty(original, "message", { value: "fixed", writable: false, enumerable: false, configurable: false });

    expect(ownMessage(structuredClone(original))).toEqual({ value: "fixed", writable: true, enumerable: false, configurable: true });
  });

  test("that is enumerable clones as a non-enumerable one", () => {
    const original = new Error("original");
    Object.defineProperty(original, "message", { value: "listed", writable: true, enumerable: true, configurable: true });

    expect(ownMessage(structuredClone(original))).toEqual({ value: "listed", writable: true, enumerable: false, configurable: true });
  });
});

describe("the order of the reads", () => {
  test("the name is read before the message's descriptor", () => {
    const original = new Error("before the name was read");
    Object.defineProperty(original, "name", {
      get() {
        original.message = "after the name was read";
        return "Error";
      },
    });

    expect(structuredClone(original).message).toBe("after the name was read");
  });

  test("the name is read before the message is converted", () => {
    const original = new Error("original");
    const log = [];
    Object.defineProperty(original, "name", { get() { log.push("name"); return "Error"; } });
    original.message = { toString() { log.push("message"); return "converted"; } };

    structuredClone(original);

    expect(log).toEqual(["name", "message"]);
  });

  test("a message the name getter turns into an accessor is not called", () => {
    const original = new Error("original");
    let calls = 0;
    Object.defineProperty(original, "name", {
      get() {
        Object.defineProperty(original, "message", { get() { calls++; return "from the getter"; } });
        return "Error";
      },
    });

    const clone = structuredClone(original);

    expect(calls).toBe(0);
    expect(ownMessage(clone)).toBe(undefined);
  });

  test("a message the name getter deletes is not copied", () => {
    const original = new Error("original");
    Object.defineProperty(original, "name", { get() { delete original.message; return "Error"; } });

    expect(ownMessage(structuredClone(original))).toBe(undefined);
  });

  test("a throw from the name getter comes before the TypeError of a Symbol message", () => {
    const original = new Error();
    original.message = Symbol("description");
    Object.defineProperty(original, "name", { get() { throw new RangeError("from the name getter"); } });

    expect(() => structuredClone(original)).toThrow(RangeError);
  });
});
