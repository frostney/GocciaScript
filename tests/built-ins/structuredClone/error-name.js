/*---
description: structuredClone compares the value an error's name property gives as it is, and converts none
features: [structuredClone]
---*/

// HTML StructuredSerializeInternal, for a value with an [[ErrorData]] slot: name is Get(value, "name"), and a name
// that is not one of the seven strings becomes "Error". Nothing converts the name, so a value that is not a string
// selects a plain Error whatever a conversion of it would give.

const prototypeOfClone = (error) => Object.getPrototypeOf(structuredClone(error));

describe("a name that is not a string", () => {
  test("an object is not converted: neither its toString nor its valueOf is called", () => {
    const original = new Error("message");
    const calls = { toString: 0, valueOf: 0 };
    original.name = {
      toString() { calls.toString++; return "TypeError"; },
      valueOf() { calls.valueOf++; return "TypeError"; },
    };

    const clone = structuredClone(original);

    expect(calls).toEqual({ toString: 0, valueOf: 0 });
    expect(Object.getPrototypeOf(clone)).toBe(Error.prototype);
    expect(clone.name).toBe("Error");
  });

  test("an object's Symbol.toPrimitive is not called", () => {
    const original = new Error("message");
    let calls = 0;
    original.name = { [Symbol.toPrimitive]() { calls++; return "RangeError"; } };

    expect(prototypeOfClone(original)).toBe(Error.prototype);
    expect(calls).toBe(0);
  });

  test("a String object holding a listed name selects a plain Error", () => {
    const original = new Error("message");
    original.name = new String("TypeError");

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("a number selects a plain Error", () => {
    const original = new Error("message");
    original.name = 7;

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("undefined selects a plain Error", () => {
    const original = new Error("message");
    original.name = undefined;

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("a Symbol selects a plain Error and does not throw", () => {
    const original = new Error("message");
    original.name = Symbol("TypeError");

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("an object on a TypeError selects a plain Error", () => {
    const original = new TypeError("message");
    let calls = 0;
    original.name = { toString() { calls++; return "RangeError"; } };

    const clone = structuredClone(original);

    expect(calls).toBe(0);
    expect(Object.getPrototypeOf(clone)).toBe(Error.prototype);
    expect(clone.message).toBe("message");
  });

  test("a number on a TypeError selects a plain Error", () => {
    const original = new TypeError("message");
    original.name = 7;

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("an object a class that extends Error keeps on its prototype is not converted", () => {
    let calls = 0;
    class Labelled extends Error {}
    Labelled.prototype.name = { toString() { calls++; return "SyntaxError"; } };
    const original = new Labelled("message");
    calls = 0;

    expect(prototypeOfClone(original)).toBe(Error.prototype);
    expect(calls).toBe(0);
  });
});

describe("a name that is a string", () => {
  test.each(["Error", "EvalError", "RangeError", "ReferenceError", "SyntaxError", "TypeError", "URIError"])(
    "%s selects that constructor's prototype",
    (name) => {
      const original = new Error("message");
      original.name = name;

      const clone = structuredClone(original);

      expect(Object.getPrototypeOf(clone)).toBe(globalThis[name].prototype);
      expect(Object.hasOwn(clone, "name")).toBe(false);
    },
  );

  test("a listed name on a TypeError selects the named constructor, not TypeError", () => {
    const original = new TypeError("message");
    original.name = "RangeError";

    expect(prototypeOfClone(original)).toBe(RangeError.prototype);
  });

  test("a listed name in another letter case selects a plain Error", () => {
    const original = new Error("message");
    original.name = "typeerror";

    expect(prototypeOfClone(original)).toBe(Error.prototype);
  });

  test("the name of a member every object inherits selects a plain Error", () => {
    const original = new Error("message");
    original.name = "constructor";

    const clone = structuredClone(original);

    expect(Object.getPrototypeOf(clone)).toBe(Error.prototype);
    expect(clone.message).toBe("message");
  });
});

describe("a name getter", () => {
  test("that throws lets the throw propagate", () => {
    const original = new Error("message");
    Object.defineProperty(original, "name", { get() { throw new RangeError("from the name getter"); } });

    expect(() => structuredClone(original)).toThrow(RangeError);
  });

  test("that returns a listed name is called once and selects that constructor", () => {
    const original = new Error("message");
    let calls = 0;
    Object.defineProperty(original, "name", { get() { calls++; return "SyntaxError"; } });

    const clone = structuredClone(original);

    expect(calls).toBe(1);
    expect(Object.getPrototypeOf(clone)).toBe(SyntaxError.prototype);
  });

  test("on a TypeError that returns a listed name is called once", () => {
    const original = new TypeError("message");
    let calls = 0;
    Object.defineProperty(original, "name", { get() { calls++; return "EvalError"; } });

    const clone = structuredClone(original);

    expect(calls).toBe(1);
    expect(Object.getPrototypeOf(clone)).toBe(EvalError.prototype);
  });

  test("of a class that extends Error is called once and selects the constructor it names", () => {
    let calls = 0;
    class Renamed extends Error {
      get name() { calls++; return "URIError"; }
    }
    const original = new Renamed("message");
    calls = 0;

    const clone = structuredClone(original);

    expect(calls).toBe(1);
    expect(Object.getPrototypeOf(clone)).toBe(URIError.prototype);
  });

  test("of a class that extends Error and throws lets the throw propagate", () => {
    class Broken extends Error {
      get name() { throw new RangeError("from the name getter"); }
    }
    const original = new Broken("message");

    expect(() => structuredClone(original)).toThrow(RangeError);
  });
});
