import { arrayHolding, objectHolding, lengthTwo } from "./helpers/self-holding.js";

class Point {
  constructor(x) {
    this.x = x;
  }
}

describe("toMatchObject", () => {
  test("matches a subset of object keys", () => {
    expect({ a: 1, b: 2 }).toMatchObject({ a: 1 });
    expect({ a: 1, b: 2 }).toMatchObject({ a: 1, b: 2 });
    expect({ a: 1 }).not.toMatchObject({ a: 1, b: 2 });
  });

  test("recurses into nested objects", () => {
    expect({ a: { b: { c: 1, d: 2 } } }).toMatchObject({ a: { b: { c: 1 } } });
    expect({ a: { b: { c: 1 } } }).not.toMatchObject({ a: { b: { c: 2 } } });
  });

  test("recurses per index through arrays of objects", () => {
    expect({ list: [{ a: 1, b: 2 }, { a: 3 }] }).toMatchObject({
      list: [{ a: 1 }, { a: 3 }],
    });
    expect([{ a: 1, b: 2 }]).toMatchObject([{ a: 1 }]);
  });

  test("requires arrays to match in length", () => {
    expect({ list: [{ a: 1 }, { a: 3 }] }).not.toMatchObject({
      list: [{ a: 1 }],
    });
    expect({ list: [{ a: 1 }] }).not.toMatchObject({
      list: [{ a: 1 }, { a: 3 }],
    });
  });

  test("compares arrays of primitives element for element", () => {
    expect({ l: [1, 2] }).toMatchObject({ l: [1, 2] });
    expect({ l: [1, 2] }).not.toMatchObject({ l: [1, 3] });
  });

  test("requires an expected key to be present", () => {
    expect({ a: 1 }).not.toMatchObject({ b: undefined });
  });

  test("ignores the object type", () => {
    expect(new Point(1)).toMatchObject({ x: 1 });
  });

  test("lets an object shape describe an array, but not the reverse", () => {
    expect({ l: [1] }).toMatchObject({ l: { 0: 1 } });
    expect({ l: [1, 2] }).toMatchObject({ l: { 0: 1 } });
    expect({ l: { 0: 1 } }).not.toMatchObject({ l: [1] });
  });

  test("matches Set and Map shapes", () => {
    expect({ s: new Set([1, 2]) }).toMatchObject({ s: new Set([2, 1]) });
    expect({ m: new Map([["a", 1]]) }).toMatchObject({
      m: new Map([["a", 1]]),
    });
  });

  test("matches asymmetric matchers inside arrays", () => {
    expect([{ a: 1 }]).toMatchObject([{ a: expect.any(Number) }]);
    expect([{ a: 1 }]).not.toMatchObject([{ a: expect.any(String) }]);
  });

  test("handles cyclic values", () => {
    // DELIBERATE DIVERGENCE for the cyclic ARRAY case, documented in
    // docs/testing-api.md.
    //
    // Vitest 4.1.10 does not hang here — it dies with "RangeError: Maximum
    // call stack size exceeded" in a few milliseconds, and it does so in BOTH
    // polarities (`toMatchObject` and `not.toMatchObject` alike), so there is
    // no vitest verdict to copy. The walk that builds its diff follows array
    // elements without a cycle guard (docs/testing-api.md names the shapes):
    // the same cyclic array nested one level inside an object that matches
    // passes cleanly, as do cyclic objects, Sets and Maps.
    //
    // Goccia terminates and reports a match, which is exactly the answer
    // vitest itself gives whenever it manages to complete. Reproducing a stack
    // overflow to be bug-compatible would be strictly worse for users.
    const leftArray = [];
    leftArray.push(leftArray);
    const rightArray = [];
    rightArray.push(rightArray);
    expect(leftArray).toMatchObject(rightArray);

    const leftSet = new Set();
    leftSet.add(leftSet);
    const rightSet = new Set();
    rightSet.add(rightSet);
    expect(leftSet).toMatchObject(rightSet);

    const leftMap = new Map();
    leftMap.set("k", leftMap);
    const rightMap = new Map();
    rightMap.set("k", rightMap);
    expect(leftMap).toMatchObject(rightMap);

    const leftObject = {};
    leftObject.self = leftObject;
    const rightObject = {};
    rightObject.self = rightObject;
    expect(leftObject).toMatchObject(rightObject);
  });

  test("terminates on a cyclic array nested inside an object", () => {
    // The nested shape is the one vitest also completes, and it agrees: match.
    const leftArray = [];
    leftArray.push(leftArray);
    const rightArray = [];
    rightArray.push(rightArray);
    expect({ v: leftArray }).toMatchObject({ v: rightArray });
  });

  test("requires an expected undefined key to be present", () => {
    // Vitest is the oracle: an expected key holding undefined still has to
    // exist on the actual side.
    expect({ a: 1 }).not.toMatchObject({ a: 1, b: undefined });
    expect({ a: 1, b: undefined }).toMatchObject({ a: 1, b: undefined });
  });

  test("requires Sets and Maps to match in size", () => {
    expect({ s: new Set([1, 2]) }).not.toMatchObject({ s: new Set([1]) });
    expect({ s: new Set([1, 2]) }).toMatchObject({ s: new Set([2, 1]) });
    expect({ m: new Map([["a", 1], ["b", 2]]) }).not.toMatchObject({
      m: new Map([["a", 1]]),
    });
    expect({ m: new Map([["a", 1]]) }).toMatchObject({
      m: new Map([["a", 1]]),
    });
  });

  test("compares expected errors by their fields", () => {
    expect({ e: new Error("x") }).toMatchObject({ e: new Error("x") });
    expect({ e: new Error("x") }).not.toMatchObject({ e: new Error("y") });
    // A plain expected object still describes a subset of the error.
    expect({ e: new Error("x") }).toMatchObject({ e: {} });
  });

  test("supports negation", () => {
    expect({ a: 1, b: 2 }).not.toMatchObject({ a: 9 });
  });

  test("reads an expected property through a getter on the prototype", () => {
    class Box {
      get size() {
        return 3;
      }
    }
    expect(new Box()).toMatchObject({ size: 3 });
  });

  test("rejects an expected value that differs from a getter on the prototype", () => {
    class Box {
      get size() {
        return 3;
      }
    }
    expect(new Box()).not.toMatchObject({ size: 4 });
  });

  test("reads a DOMException's name, message and code from its prototype", () => {
    const e = new DOMException("m", "AbortError");
    expect(Object.keys(e)).toEqual([]);
    expect(e).toMatchObject({ name: "AbortError", message: "m", code: 20 });
  });

  test("rejects a DOMException code that differs", () => {
    expect(new DOMException("m", "AbortError")).not.toMatchObject({ code: 8 });
  });

  test("does not read through a function in the prototype chain", () => {
    const f = () => {};
    f.x = 1;
    expect(Object.create(f)).not.toMatchObject({ x: 1 });
  });

  test("reads a property inherited from a null-prototype object", () => {
    const base = Object.assign(Object.create(null), { x: 1 });
    expect(Object.create(base)).toMatchObject({ x: 1 });
  });

  test("does not count a property inherited from Object.prototype", () => {
    expect({}).not.toMatchObject({ toString: Object.prototype.toString });
    expect({ a: 1 }).not.toMatchObject({ hasOwnProperty: Object.prototype.hasOwnProperty });
  });
});

// Vitest is the oracle: its subsetEquality requires every key of an expected
// object with every(), which holds for no keys whatever the received value is,
// and looks a key up on an object only (hasPropertyInObject). Arrays, Sets,
// Maps, Dates and errors are not such shapes there.
describe("toMatchObject with a shape without keys and a value that is not an object", () => {
  class Empty {}

  test("a number matches {}", () => {
    expect(0).toMatchObject({});
  });

  test("a string matches {}", () => {
    expect("x").toMatchObject({});
  });

  test("a boolean matches {}", () => {
    expect(true).toMatchObject({});
  });

  test("a bigint matches {}", () => {
    expect(1n).toMatchObject({});
  });

  test("a symbol matches {}", () => {
    expect(Symbol("s")).toMatchObject({});
  });

  test("null matches {}", () => {
    expect(null).toMatchObject({});
  });

  test("undefined matches {}", () => {
    expect(undefined).toMatchObject({});
  });

  test("the negated form fails for a primitive", () => {
    expect(() => expect(0).not.toMatchObject({})).toThrow(Error);
  });

  test("an asymmetric matcher given as the expected value matches a primitive", () => {
    expect(5).toMatchObject(expect.any(Number));
  });

  test("the negated form fails for an asymmetric matcher that matches the primitive", () => {
    expect(() => expect("x").not.toMatchObject(expect.any(String))).toThrow(Error);
  });

  test("a string matches {} under a key", () => {
    expect({ a: "x" }).toMatchObject({ a: {} });
  });

  test("null matches {} under a key", () => {
    expect({ a: null }).toMatchObject({ a: {} });
  });

  test("undefined held by a key matches {}", () => {
    expect({ a: undefined }).toMatchObject({ a: {} });
  });

  test("a number matches {} as an array element", () => {
    expect([1]).toMatchObject([{}]);
  });

  test("null matches {} as an array element", () => {
    expect([null]).toMatchObject([{}]);
  });

  test("a primitive matches {} as a Set member", () => {
    expect(new Set([1])).toMatchObject(new Set([{}]));
  });

  test("a primitive matches {} as a Map value", () => {
    expect(new Map([["k", "x"]])).toMatchObject(new Map([["k", {}]]));
  });

  test("undefined matches {} as a Set member", () => {
    expect(new Set([undefined])).toMatchObject(new Set([{}]));
  });

  test("null matches {} as a Map value", () => {
    expect(new Map([["k", null]])).toMatchObject(new Map([["k", {}]]));
  });

  test("a primitive Map key matches {}", () => {
    expect(new Map([[1, "v"]])).toMatchObject(new Map([[{}, "v"]]));
  });

  test("a class instance without own keys matches a primitive", () => {
    expect(0).toMatchObject(new Empty());
  });

  test("an object with only symbol keys matches a primitive", () => {
    expect(0).toMatchObject({ [Symbol("s")]: 1 });
  });

  test("a null-prototype object without keys matches a primitive", () => {
    expect("x").toMatchObject(Object.create(null));
  });

  test("an object with only inherited keys matches a primitive", () => {
    expect(0).toMatchObject(Object.create({ x: 1 }));
  });

  test("an object with only non-enumerable keys matches a primitive", () => {
    expect(0).toMatchObject(Object.defineProperty({}, "x", { value: 1 }));
  });

  test("a RegExp matches a primitive under a key", () => {
    expect({ a: 0 }).toMatchObject({ a: /x/ });
  });

  test("a Number object matches a primitive under a key", () => {
    expect({ a: "x" }).toMatchObject({ a: new Number(1) });
  });

  test("an empty typed array matches a primitive under a key", () => {
    expect({ a: null }).toMatchObject({ a: new Uint8Array(0) });
  });

  test("an empty array does not match a primitive", () => {
    expect(0).not.toMatchObject([]);
  });

  test("an empty Set does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Set() });
  });

  test("an empty Map does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Map() });
  });

  test("an expected Date does not match a primitive", () => {
    expect({ a: 0 }).not.toMatchObject({ a: new Date(0) });
  });

  test("an expected error does not match a primitive", () => {
    expect({ a: "x" }).not.toMatchObject({ a: new Error("x") });
  });

  test("a key the shape names is not looked up on a string", () => {
    expect("x").not.toMatchObject({ length: 1 });
  });

  test("a primitive fails a shape with keys with the matcher's message", () => {
    const mismatch = () => expect(0).toMatchObject({ a: 1 });
    expect(mismatch).toThrow(Error);
    expect(mismatch).toThrow("Expected 0 to match object { a: 1 }");
  });

  test("an undefined array element does not match {}", () => {
    expect([undefined]).not.toMatchObject([{}]);
  });

  test("an array hole does not match {}", () => {
    expect([, 1]).not.toMatchObject([{}, 1]);
  });

  test("an undefined array element does not match an asymmetric matcher that accepts undefined", () => {
    expect([undefined]).not.toMatchObject([expect.toBeOneOf([undefined, 1])]);
  });

  test("an undefined array element matches an undefined one", () => {
    expect([undefined, 1]).toMatchObject([undefined, 1]);
  });

  test("a String object's own key holding undefined does not match {}", () => {
    const received = new String("a");
    received.k = undefined;
    const expected = new String("a");
    expected.k = {};
    expect(received).not.toMatchObject(expected);
  });

  // Vitest throws a TypeError here, reading the shape's next key off the value;
  // with no verdict to copy, the miss is reported as for a primitive
  test("null under a key does not match a shape that points back at itself", () => {
    const shape = {};
    shape.y = shape;
    expect({ x: null }).not.toMatchObject({ x: shape });
  });

  test("undefined under a key does not match a shape that points back at itself", () => {
    const shape = {};
    shape.y = shape;
    expect({ x: undefined }).not.toMatchObject({ x: shape });
  });

  test("null met where a cycle of the shape closes does not match", () => {
    const shape = {};
    shape.y = { z: shape };
    expect({ y: { z: null } }).not.toMatchObject(shape);
  });
});

// Vitest is the oracle: its subsetEquality takes an object for a shape, and its
// hasPropertyInObject finds no key on a function. So a function, at the top or
// inside objects and arrays, is matched by itself, by a shape without keys or
// by an asymmetric matcher, and an expected function matches nothing but itself
// or an asymmetric matcher given as the received value.
describe("toMatchObject with a function", () => {
  const withKey = () => {
    const f = () => {};
    f.x = 1;
    return f;
  };

  test("does not match a received function by its own key", () => {
    expect(withKey()).not.toMatchObject({ x: 1 });
  });

  test("fails for a received function that has the key the shape names", () => {
    expect(() => expect(withKey()).toMatchObject({ x: 1 })).toThrow(Error);
  });

  test("does not match a received function by a key it inherits", () => {
    const f = () => {};
    Object.setPrototypeOf(f, { x: 1 });
    expect(f).not.toMatchObject({ x: 1 });
  });

  test("does not match a received function by its name", () => {
    const named = () => {};
    expect(named).not.toMatchObject({ name: "named" });
  });

  test("does not match a class by a static field", () => {
    class Config {
      static x = 1;
    }
    expect(Config).not.toMatchObject({ x: 1 });
  });

  test("does not match a class by a static field it inherits", () => {
    class Base {
      static x = 1;
    }
    class Derived extends Base {}
    expect(Derived).not.toMatchObject({ x: 1 });
  });

  test("does not match a bound function by its own key", () => {
    const bound = (() => {}).bind(null);
    bound.x = 1;
    expect(bound).not.toMatchObject({ x: 1 });
  });

  test("does not match an async function by its own key", () => {
    const f = async () => {};
    f.x = 1;
    expect(f).not.toMatchObject({ x: 1 });
  });

  test("does not match a generator function by its own key", () => {
    const g = { *g() {} }.g;
    g.x = 1;
    expect(g).not.toMatchObject({ x: 1 });
  });

  test("does not match a mock function by its own key", () => {
    const m = mock();
    m.x = 1;
    expect(m).not.toMatchObject({ x: 1 });
  });

  test("does not match a Proxy of a function by its own key", () => {
    expect(new Proxy(withKey(), {})).not.toMatchObject({ x: 1 });
  });

  test("does not match a received function by a key holding a function", () => {
    const f = () => {};
    const g = () => {};
    f.g = g;
    expect(f).not.toMatchObject({ g });
  });

  test("matches a received function with a shape without keys", () => {
    expect(withKey()).toMatchObject({});
  });

  test("matches a received function through an asymmetric matcher", () => {
    expect(withKey()).toMatchObject(expect.objectContaining({ x: 1 }));
  });

  test("matches a function with itself", () => {
    const f = withKey();
    expect(f).toMatchObject(f);
  });

  test("does not match a function with another function that has the same keys", () => {
    expect(withKey()).not.toMatchObject(withKey());
  });

  test("does not match a class with another class that has the same static field", () => {
    class Left {
      static x = 1;
    }
    class Right {
      static x = 1;
    }
    expect(Left).not.toMatchObject(Right);
  });

  test("does not match an object with an expected function that has its keys", () => {
    expect({ x: 1 }).not.toMatchObject(withKey());
  });

  test("does not match an object with an expected function without keys", () => {
    expect({ x: 1 }).not.toMatchObject(() => {});
  });

  test("matches a nested function by identity", () => {
    const f = withKey();
    expect({ f, other: 1 }).toMatchObject({ f });
  });

  test("does not match a nested function with a shape that names its key", () => {
    expect({ f: withKey() }).not.toMatchObject({ f: { x: 1 } });
  });

  test("matches a nested function with a shape without keys", () => {
    expect({ f: withKey() }).toMatchObject({ f: {} });
  });

  test("does not match a nested function with another function", () => {
    expect({ f: withKey() }).not.toMatchObject({ f: withKey() });
  });

  test("does not match a nested object with an expected function", () => {
    expect({ f: { x: 1 } }).not.toMatchObject({ f: withKey() });
  });

  test("does not match a function in an array with a shape that names its key", () => {
    expect([withKey()]).not.toMatchObject([{ x: 1 }]);
  });

  test("does not match a function in an array with another function", () => {
    expect([withKey()]).not.toMatchObject([withKey()]);
  });

  test("matches a method with an asymmetric matcher", () => {
    expect({ m() {} }).toMatchObject({ m: expect.any(Function) });
  });

  test("does not follow a cycle through a received function", () => {
    const f = () => {};
    const o = { f };
    f.o = o;
    expect(o).not.toMatchObject({ f: { o: {} } });
  });

  test("reads the shape's getter before it refuses a received function that has the key", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect(withKey()).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("reads the shape's getter before it refuses a received function without the key", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect(() => {}).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("reads no later key of the shape once a received function has missed the first", () => {
    let reads = 0;
    const shape = { a: 1, get x() { reads++; return 1; } };
    expect(withKey()).not.toMatchObject(shape);
    expect(reads).toBe(0);
  });

  // below a shape object already under comparison, Vitest's subsetEquality
  // compares the key in full without asking hasPropertyInObject
  test("matches a received function's key below a shape that points back at itself", () => {
    const shape = {};
    shape.self = shape;
    const f = () => {};
    f.self = shape;
    expect({ self: f }).toMatchObject(shape);
  });

  test("does not match a received function without the key below a shape that points back at itself", () => {
    const shape = {};
    shape.self = shape;
    expect({ self: () => {} }).not.toMatchObject(shape);
  });
});

// Vitest's subsetEquality reads an expected value before it looks for the key on the received value.
describe("toMatchObject with a getter on the shape", () => {
  test("reads the getter before it looks for the key on a received object without it", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect({}).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("reads the getter for a key the received object has", () => {
    const shape = { get x() { throw new RangeError("getter reached"); } };
    expect(() => expect({ x: 1 }).not.toMatchObject(shape)).toThrow(RangeError);
  });

  test("reads no later key once the received object has missed the first", () => {
    let reads = 0;
    const shape = { a: 1, get x() { reads++; return 1; } };
    expect({}).not.toMatchObject(shape);
    expect(reads).toBe(0);
  });
});

// Same exposure as toEqual: see that file for the rationale.
describe.runIf(typeof Goccia !== "undefined")("toMatchObject under explicit GC", () => {
  // A bare gc() usually leaves the freed slot readable; the allocation churn
  // afterwards is what makes a collected value observable.
  const gcChurn = () => {
    Goccia.gc();
    let total = 0;
    for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
      const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
      total += scratch.a + scratch.b[0];
    }
    return total;
  };

  // Reachable only from the expectation while the comparison runs.
  const freshExpected = () => ({
    get k() {
      gcChurn();
      return { x: 1, arr: [1, 2, 3] };
    },
  });

  test("matches through getters that collect", () => {
    expect({ k: { x: 1, arr: [1, 2, 3] }, extra: "tail" }).toMatchObject(
      freshExpected(),
    );
  });

  test("keeps a temporary actual alive across the partial walk", () => {
    expect([{ k: { x: 1, arr: [1, 2, 3] } }]).toContainEqual(freshExpected());
  });
});

describe("toMatchObject with typed arrays", () => {
  test("requires an expected typed array to match in full", () => {
    expect({ buf: new Uint8Array([1, 2]) }).toMatchObject({
      buf: new Uint8Array([1, 2]),
    });
    expect({ buf: new Uint8Array([1, 2]) }).not.toMatchObject({
      buf: new Uint8Array([1]),
    });
    expect(new Uint8Array([1, 2])).not.toMatchObject(new Uint8Array([2, 1]));
  });

  test("lets a plain object describe some of the elements", () => {
    expect(new Uint8Array([1, 2])).toMatchObject({ 0: 1 });
    expect(new Uint8Array([1, 2])).not.toMatchObject({ 0: 2 });
  });

  test("lets a typed array describe index keys of another kind of value", () => {
    expect({ 0: 1, 1: 2, 2: 3 }).toMatchObject(new Uint8Array([1, 2]));
    expect([1, 2]).toMatchObject(new Uint8Array([1, 2]));
    expect({ 0: 9, 1: 2 }).not.toMatchObject(new Uint8Array([1, 2]));
  });
});

describe("toMatchObject with Set and Map", () => {
  test("matches Set members as subsets while requiring equal size", () => {
    expect(new Set([{ a: 1, b: 2 }])).toMatchObject(new Set([{ a: 1 }]));
    expect({ s: new Set([{ a: 1, b: 2 }]) }).toMatchObject({
      s: new Set([{ a: 1 }]),
    });
    expect([new Set([{ a: 1, b: 2 }])]).toMatchObject([new Set([{ a: 1 }])]);
    expect(new Set([1, 2])).not.toMatchObject(new Set([1]));
    expect(new Set([1])).not.toMatchObject(new Set([1, 2]));
    expect({}).not.toMatchObject(new Set());
    expect(new Set()).not.toMatchObject(new Map());
    expect(new Set([1])).toMatchObject({});
  });

  test("matches Map values and object keys as subsets while requiring equal size", () => {
    expect(new Map([["k", { a: 1, b: 2 }]])).toMatchObject(
      new Map([["k", { a: 1 }]]),
    );
    expect(
      new Map([[{ k: 1, extra: 2 }, { v: 10, extra: 20 }]]),
    ).toMatchObject(new Map([[{ k: 1 }, { v: 10 }]]));
    expect(new Map([[{ k: 1, extra: 2 }, { v: 10 }]])).not.toMatchObject(
      new Map([[{ k: 2 }, { v: 10 }]]),
    );
    expect(new Map([[{ k: 1 }, { v: 10 }]])).not.toMatchObject(
      new Map([[{ k: 1, extra: 2 }, { v: 10 }]]),
    );
    expect(new Map([["a", 1], ["b", 2]])).not.toMatchObject(
      new Map([["a", 1]]),
    );
    expect({}).not.toMatchObject(new Map());
    expect(new Map([["a", 1]])).toMatchObject({});
  });

  test("scans Set members and Map entries existentially when a shape matches several", () => {
    expect(new Set([{ a: 1, b: 2 }, { a: 1, b: 3 }])).toMatchObject(
      new Set([{ a: 1 }, { c: 9 }]),
    );
    expect(new Set([{ a: 1, b: 2 }, { a: 1, b: 3 }])).toMatchObject(
      new Set([{ a: 1 }, { a: 1, b: 3 }]),
    );
    expect(new Set([{ a: 1, b: 2 }, { x: 1 }])).not.toMatchObject(
      new Set([{ a: 1 }, { a: 1, b: 2 }]),
    );
    expect(new Set([{ a: 1 }, { c: 9 }])).not.toMatchObject(
      new Set([{ a: 1, b: 2 }, { a: 1, b: 3 }]),
    );
    expect(
      new Map([[{ a: 1, b: 2 }, 1], [{ a: 1, b: 3 }, 1]]),
    ).toMatchObject(new Map([[{ a: 1 }, 1], [{ c: 9 }, 1]]));
    expect(
      new Map([["a", { x: 1, y: 2 }], ["b", { x: 1, y: 3 }]]),
    ).not.toMatchObject(new Map([["a", { x: 1 }], ["c", { x: 1 }]]));
    const sharedKey = { a: 1, b: 2 };
    expect(
      new Map([[sharedKey, { v: 1, extra: 2 }], [{ a: 1, c: 3 }, { v: 1 }]]),
    ).toMatchObject(new Map([[sharedKey, { v: 999 }], [{ a: 1 }, { v: 1 }]]));
  });

  test("matches nested containers by the subset rule", () => {
    expect(new Set([new Set([{ a: 1, b: 2 }])])).toMatchObject(
      new Set([new Set([{ a: 1 }])]),
    );
    expect(
      new Map([["outer", new Map([["inner", { a: 1, b: 2 }]])]]),
    ).toMatchObject(new Map([["outer", new Map([["inner", { a: 1 }]])]]));
    expect(new Set([new Map([["k", [{ a: 1, b: 2 }]]])])).toMatchObject(
      new Set([new Map([["k", [{ a: 1 }]]])]),
    );
    expect(
      new Map([[new Set([{ k: 1, x: 2 }]), new Set([{ v: 3, y: 4 }])]]),
    ).toMatchObject(new Map([[new Set([{ k: 1 }]), new Set([{ v: 3 }])]]));
  });

  test("applies the function rule inside Sets and Maps", () => {
    const fn1 = () => {};
    fn1.x = 1;
    const fn2 = () => {};
    fn2.x = 1;
    class Box {
      static x = 1;
    }
    expect(new Set([fn1])).toMatchObject(new Set([{}]));
    expect(new Set([Box])).toMatchObject(new Set([{}]));
    expect(new Set([fn1])).not.toMatchObject(new Set([{ x: 1 }]));
    expect(new Set([Box])).not.toMatchObject(new Set([{ x: 1 }]));
    expect(new Set([fn1])).toMatchObject(new Set([fn1]));
    expect(new Set([fn1])).not.toMatchObject(new Set([fn2]));
    expect(new Set([{ x: 1 }])).not.toMatchObject(new Set([fn1]));
    expect(new Map([["k", fn1]])).toMatchObject(new Map([["k", {}]]));
    expect(new Map([["k", fn1]])).not.toMatchObject(new Map([["k", { x: 1 }]]));
    expect(new Map([[fn1, 1]])).toMatchObject(new Map([[{}, 1]]));
    expect(new Map([[fn1, 1]])).not.toMatchObject(new Map([[{ x: 1 }, 1]]));
  });

  test("supports asymmetric matchers, NaN, and signed zero inside Sets and Maps", () => {
    expect(new Set([{ a: 1, b: 2 }])).toMatchObject(
      new Set([{ a: expect.any(Number) }]),
    );
    expect(new Map([["k", { a: 1, b: 2 }]])).toMatchObject(
      new Map([["k", { a: expect.any(Number) }]]),
    );
    expect(new Set([NaN])).toMatchObject(new Set([NaN]));
    expect(new Set([-0])).toMatchObject(new Set([+0]));
    expect(new Map([[NaN, { a: 1, b: 2 }]])).toMatchObject(
      new Map([[NaN, { a: 1 }]]),
    );
    expect(new Map([["k", -0]])).not.toMatchObject(new Map([["k", +0]]));
  });

  test("handles cycles through Sets and Maps as Vitest does", () => {
    const directSetA = new Set([{ x: 1, extra: 2 }]);
    directSetA.add(directSetA);
    const directSetB = new Set([{ x: 1 }]);
    directSetB.add(directSetB);
    expect(directSetA).toMatchObject(directSetB);
    expect({ s: directSetA }).toMatchObject({ s: directSetB });

    const setA = new Set();
    const objA = { v: 1, extra: 2, s: setA };
    setA.add(objA);
    const setB = new Set();
    const objB = { v: 1, s: setB };
    setB.add(objB);
    expect(setA).toMatchObject(setB);
    expect(objA).not.toMatchObject(objB);
    expect({ root: setA }).not.toMatchObject({ root: setB });

    const eqSetA = new Set();
    const eqObjA = { v: 1, s: eqSetA };
    eqSetA.add(eqObjA);
    const eqSetB = new Set();
    const eqObjB = { v: 1, s: eqSetB };
    eqSetB.add(eqObjB);
    expect(eqObjA).toMatchObject(eqObjB);
    expect({ root: eqSetA }).toMatchObject({ root: eqSetB });

    const unrolledSet = new Set([new Set([new Set()])]);
    const cyclicSet = new Set();
    cyclicSet.add(cyclicSet);
    expect(unrolledSet).not.toMatchObject(cyclicSet);
    expect(cyclicSet).not.toMatchObject(new Set([new Set([{}])]));
    expect(cyclicSet).toMatchObject(new Set([cyclicSet]));

    const twoCycleA1 = new Set();
    const twoCycleA2 = new Set([twoCycleA1]);
    twoCycleA1.add(twoCycleA2);
    expect(twoCycleA1).toMatchObject(cyclicSet);
    expect(cyclicSet).not.toMatchObject(twoCycleA1);

    const directMapA = new Map([["o", { x: 1, extra: 2 }]]);
    directMapA.set("k", directMapA);
    const directMapB = new Map([["o", { x: 1 }]]);
    directMapB.set("k", directMapB);
    expect(directMapA).toMatchObject(directMapB);
    expect({ m: directMapA }).toMatchObject({ m: directMapB });

    const keySelfMapA = new Map();
    keySelfMapA.set(keySelfMapA, { x: 1, extra: 2 });
    const keySelfMapB = new Map();
    keySelfMapB.set(keySelfMapB, { x: 1 });
    expect(keySelfMapA).toMatchObject(keySelfMapB);

    const mapA = new Map();
    const mObjA = { v: 1, extra: 2, m: mapA };
    mapA.set("k", mObjA);
    const mapB = new Map();
    const mObjB = { v: 1, m: mapB };
    mapB.set("k", mObjB);
    expect(mapA).toMatchObject(mapB);
    expect(mObjA).not.toMatchObject(mObjB);
    expect({ root: mapA }).not.toMatchObject({ root: mapB });

    const cyclicMap = new Map();
    cyclicMap.set("k", cyclicMap);
    expect(new Map([["k", new Map([["k", new Map()]])]])).not.toMatchObject(
      cyclicMap,
    );
    expect(cyclicMap).not.toMatchObject(new Map([["k", cyclicMap]]));
  });

  test("short-circuits identical Set members and Map keys without invoking getters", () => {
    const throwing = {
      get x() {
        throw new RangeError("getter reached");
      },
    };
    expect(new Set([throwing])).toMatchObject(new Set([throwing]));
    expect(new Map([[throwing, 1]])).toMatchObject(new Map([[throwing, 1]]));
    expect(() =>
      expect(new Map([["k", throwing]])).toMatchObject(
        new Map([["k", throwing]]),
      ),
    ).toThrow(RangeError);
  });
});

describe("toMatchObject through a cycle", () => {
  test("matches an equal shape through a cycle", () => {
    const a = { v: 1 };
    a.self = a;
    const b = { v: 1 };
    b.self = b;
    expect(a).toMatchObject(b);
  });

  test("rejects a received object with an extra key on a cyclic shape", () => {
    const a = { v: 1, extra: 2 };
    a.self = a;
    const b = { v: 1 };
    b.self = b;
    expect(a).not.toMatchObject(b);
  });

  test("rejects a nested value with an extra key inside a cyclic shape", () => {
    const a = { v: { k: 1 } };
    a.self = a;
    const b = { v: {} };
    b.self = b;
    expect(a).not.toMatchObject(b);
    expect({ v: { k: 1 }, extra: 2 }).toMatchObject({ v: {} });
  });

  test("rejects an extra key on a cycle two levels down", () => {
    const a = { in: { v: 1, extra: 2 } };
    a.in.up = a;
    const b = { in: { v: 1 } };
    b.in.up = b;
    expect(a).not.toMatchObject(b);
  });

  test("rejects an unrolled received object against a cyclic shape", () => {
    const a = { v: 1, self: { v: 1, self: { v: 1 } } };
    const b = { v: 1 };
    b.self = b;
    expect(a).not.toMatchObject(b);
    expect({ v: 1, self: null }).not.toMatchObject(b);
    expect({ v: 1, self: 42 }).not.toMatchObject(b);
    expect({ v: 1, self: { v: 1 } }).not.toMatchObject(b);
  });

  test("treats the same shape under sibling keys as a DAG, not a cycle", () => {
    const sub = { a: 1 };
    expect({
      x: { a: 1, extra: 2 },
      y: { a: 1, extra: 3 },
    }).toMatchObject({ x: sub, y: sub });
    expect({
      p: { x: { a: 1, extra: 2 } },
      q: { y: { a: 1, extra: 3 } },
    }).toMatchObject({ p: { x: sub }, q: { y: sub } });
  });

  test("keeps subset matching outside a cycle", () => {
    const cyclicReceived = { v: 1, extra: 2 };
    cyclicReceived.self = cyclicReceived;
    expect(cyclicReceived).toMatchObject({ v: 1, self: { v: 1 } });

    const a = { topExtra: 99, sub: { v: 1 } };
    a.sub.self = a.sub;
    const b = { sub: { v: 1 } };
    b.sub.self = b.sub;
    expect(a).toMatchObject(b);

    const aUp = { topExtra: 99, in: { v: 1 } };
    aUp.in.up = aUp;
    const bUp = { in: { v: 1 } };
    bUp.in.up = bUp;
    expect(aUp).not.toMatchObject(bUp);
  });

  test("handles cycles through arrays", () => {
    const directA = [{ v: 1, extra: 2 }];
    directA.push(directA);
    const directB = [{ v: 1 }];
    directB.push(directB);
    expect({ x: directA }).toMatchObject({ x: directB });

    const arrA = [];
    const objA = { v: 1, extra: 2, back: arrA };
    arrA.push(objA);
    const arrB = [];
    const objB = { v: 1, back: arrB };
    arrB.push(objB);
    // Vitest's toMatchObject overflows the stack on the next three in both polarities while it builds its diff; its
    // comparison answers no match, which Goccia reports (docs/testing-api.md)
    expect(objA).not.toMatchObject(objB);
    expect(arrA).not.toMatchObject(arrB);
    expect({ x: arrA }).not.toMatchObject({ x: arrB });

    const eqArrA = [];
    const eqObjA = { v: 1, back: eqArrA };
    eqArrA.push(eqObjA);
    const eqArrB = [];
    const eqObjB = { v: 1, back: eqArrB };
    eqArrB.push(eqObjB);
    expect(eqObjA).toMatchObject(eqObjB);

    const oneA = [];
    oneA.push(oneA);
    const twoB1 = [];
    const twoB2 = [twoB1];
    twoB1.push(twoB2);
    // cycles of different periods: the same overflow in Vitest, whose comparison answers no match
    expect({ x: oneA }).not.toMatchObject({ x: twoB1 });
    expect({ x: twoB1 }).not.toMatchObject({ x: oneA });

    const sharedArr = [{ a: 1 }];
    expect([[{ a: 1, extra: 2 }], [{ a: 1, extra: 3 }]]).toMatchObject([
      sharedArr,
      sharedArr,
    ]);
  });

  test("a cycle through an object and an array is unequal to one of a different period", () => {
    // Vitest overflows the stack building the diff here (docs/testing-api.md); its comparison answers no match
    const period1 = () => {
      const a = { v: 1 };
      a.n = [a];
      return a;
    };
    const period2 = () => {
      const b1 = { v: 1 };
      const b2 = { v: 1, n: [b1] };
      b1.n = [b2];
      return b1;
    };
    expect(period1()).not.toMatchObject(period2());
    expect(period2()).not.toMatchObject(period1());
    expect({ k: period1() }).not.toMatchObject({ k: period2() });
  });

  test("the full comparison that closes a cycle pairs a String object met again with its first partner", () => {
    const self = () => {
      const s = new String("a");
      s.self = s;
      return s;
    };
    const ring = () => {
      const a = new String("a");
      const b = new String("a");
      const c = new String("a");
      a.self = b;
      b.self = c;
      c.self = a;
      return a;
    };
    expect({ x: self() }).not.toMatchObject({ x: ring() });
    expect({ x: ring() }).toMatchObject({ x: self() });
  });

  test("compares functions, asymmetric matchers, undefined keys, and prototype getters on a cycle", () => {
    const f = () => {};
    const aFn = { v: 1, f };
    aFn.self = aFn;
    const bFn = { v: 1, f };
    bFn.self = bFn;
    expect(aFn).toMatchObject(bFn);

    const bEmpty = { v: 1, f: {} };
    bEmpty.self = bEmpty;
    expect(aFn).not.toMatchObject(bEmpty);

    const aNum = { v: 1 };
    aNum.self = aNum;
    const bAny = { v: expect.any(Number) };
    bAny.self = bAny;
    expect(aNum).toMatchObject(bAny);

    const aNumExtra = { v: 1, extra: 2 };
    aNumExtra.self = aNumExtra;
    expect(aNumExtra).not.toMatchObject(bAny);

    const aContaining = { v: { k: 1, extra: 2 } };
    aContaining.self = aContaining;
    const bContaining = { v: expect.objectContaining({ k: 1 }) };
    bContaining.self = bContaining;
    expect(aContaining).toMatchObject(bContaining);

    const aUndef = { v: 1, extra: undefined };
    aUndef.self = aUndef;
    const bPlain = { v: 1 };
    bPlain.self = bPlain;
    expect(aUndef).toMatchObject(bPlain);

    class Box {
      get v() {
        return 1;
      }
    }
    const aGetter = new Box();
    aGetter.self = aGetter;
    expect(aGetter).not.toMatchObject(bPlain);
  });
});

describe("toMatchObject with Dates, String objects and tagged functions", () => {
  class SubDate extends Date {}

  test("compares expected Dates in full, top-level and nested", () => {
    expect(new Date(0)).toMatchObject(new Date(0));
    expect(new Date(0)).not.toMatchObject(new Date(1));
    expect(new Date(NaN)).toMatchObject(new Date(NaN));
    expect(new Date(0)).not.toMatchObject(new Date(NaN));
    expect({ d: new Date(0) }).toMatchObject({ d: new Date(0) });
    expect({ d: new Date(0) }).not.toMatchObject({ d: new Date(1) });
    expect({}).not.toMatchObject(new Date(0));
    expect(new Date(0)).toMatchObject({});
    expect(new Date(0)).not.toMatchObject(Object.create(Date.prototype));
    expect(new SubDate(0)).not.toMatchObject(new Date(1));
    expect(new Date(0)).toMatchObject(new SubDate(0));
    expect(new Date(0)).toMatchObject(Object.assign(new Date(0), { extra: 1 }));
    // without Date.prototype an expected Date is a shape with no keys, as Vitest's instanceof Date decides
    expect(new Date(5)).toMatchObject(Object.setPrototypeOf(new Date(0), null));
  });

  test("compares a Date or RegExp against an expected function tagged as one", () => {
    const fakeDate0 = () => {};
    fakeDate0[Symbol.toStringTag] = "Date";
    fakeDate0.valueOf = () => 0;
    expect(new Date(0)).toMatchObject(fakeDate0);

    const fakeDate1 = () => {};
    fakeDate1[Symbol.toStringTag] = "Date";
    fakeDate1.valueOf = () => 1;
    expect(new Date(0)).not.toMatchObject(fakeDate1);

    const fakeRegExp = () => {};
    fakeRegExp[Symbol.toStringTag] = "RegExp";
    fakeRegExp.source = "a";
    fakeRegExp.flags = "g";
    expect(/a/g).toMatchObject(fakeRegExp);
    expect(/a/i).not.toMatchObject(fakeRegExp);
  });

  test("compares two String objects by value and own keys, and one against a plain object as a subset", () => {
    expect(new String("a")).toMatchObject(new String("a"));
    expect(new String("a")).not.toMatchObject(new String("b"));
    expect(new String("ab")).not.toMatchObject(new String("a"));
    expect(new String("ab")).toMatchObject({ 0: "a" });
    expect({ 0: "a", 1: "b" }).toMatchObject(new String("a"));
    expect({}).toMatchObject(new String(""));
    expect(Object.assign(new String("a"), { extra: 1 })).not.toMatchObject(new String("a"));
  });

  test("matches two String objects' own entries in order and count, each value as a subset", () => {
    const str = (v, extra) => Object.assign(new String(v), extra);
    expect(new String("a")).not.toMatchObject(str("a", { x: undefined }));
    expect(str("a", { x: { p: 1, q: 2 } })).toMatchObject(str("a", { x: { p: 1 } }));
    expect({ s: str("a", { x: { p: 1, q: 2 } }) }).toMatchObject({ s: str("a", { x: { p: 1 } }) });
    expect(str("a", { x: { p: 1 } })).not.toMatchObject(str("a", { x: { p: 2 } }));

    const a = new String("a");
    a.self = a;
    const b = new String("a");
    b.self = b;
    expect(a).toMatchObject(b);
    // without String.prototype it has no iterator for Vitest's iterableEquality, so it is a shape of index keys
    expect(new String("ab")).toMatchObject(Object.setPrototypeOf(new String("a"), null));
  });

  test("matches two String objects as iterables: no valueOf call, the same constructor, live iteration", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const thrower = () => { throw new Error("called"); };
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    class SubString extends String {}
    expect(hide(new String("a"), "valueOf", thrower)).toMatchObject(new String("a"));
    expect(new String("a")).toMatchObject(hide(new String("a"), "valueOf", thrower));
    expect(hide(new String("a"), "valueOf", () => "b")).toMatchObject(new String("a"));
    expect(new SubString("a")).not.toMatchObject(new String("a"));
    expect(new String("a")).not.toMatchObject(new SubString("a"));
    expect({ s: new SubString("a") }).not.toMatchObject({ s: new String("a") });
    expect(new SubString("a")).toMatchObject(new SubString("a"));
    expect(hide(new String("a"), "toString", () => "b")).not.toMatchObject(new String("a"));
    expect(hide(new String("ab"), Symbol.iterator, gen("a", "c"))).not.toMatchObject(new String("ab"));
    expect(hide(new String("a"), "size", 1)).not.toMatchObject(new String("a"));
    // without an iterator the expected String object is a shape of index keys
    expect(hide(new String("a"), Symbol.iterator, undefined)).toMatchObject(new String("a"));
    expect(new String("ab")).toMatchObject(hide(new String("a"), Symbol.iterator, undefined));
  });

  test("reads an unmodified String object from the captured intrinsics beside a modified one", () => {
    const hide = (o, k, value) => Object.defineProperty(o, k, { value, configurable: true, writable: true });
    const gen = (...values) => ({ *g() { yield* values; } }).g;
    // every member the comparison reads of the modified object is its own, so only the unmodified one could reach
    // String.prototype
    const modified = (text, ...values) => {
      const s = hide(new String(text), Symbol.iterator, gen(...values));
      return hide(hide(s, "constructor", String), "size", undefined);
    };
    const replacing = (keys, descriptor, run) => {
      const saved = keys.map((k) => Object.getOwnPropertyDescriptor(String.prototype, k));
      keys.forEach((k) => Object.defineProperty(String.prototype, k, { ...descriptor, configurable: true }));
      try {
        run();
      } finally {
        keys.forEach((k, i) => {
          if (saved[i] === undefined) delete String.prototype[k];
          else Object.defineProperty(String.prototype, k, saved[i]);
        });
      }
    };
    const throwing = { get() { throw new Error("String.prototype was read"); } };
    replacing([Symbol.iterator, "constructor", "size", "toString", Symbol.toPrimitive], throwing, () => {
      expect(modified("ab", "a", "b")).toMatchObject(new String("ab"));
      expect(new String("ab")).toMatchObject(modified("ab", "a", "b"));
      expect(modified("ab", "a", "c")).not.toMatchObject(new String("ab"));
      expect({ s: new String("ab") }).toMatchObject({ s: modified("ab", "a", "b") });
    });
    replacing([Symbol.iterator], { value: gen("z", "z"), writable: true }, () => {
      expect(modified("ab", "a", "b")).toMatchObject(new String("ab"));
      expect(new String("ab")).not.toMatchObject(modified("ab", "z", "z"));
    });
  });

  test("treats expected RegExp, Number, Boolean, Temporal and URL objects as shapes", () => {
    expect(/a/).toMatchObject(/b/);
    expect({}).toMatchObject(/a/);
    expect(new Number(1)).toMatchObject(new Number(2));
    expect(new Boolean(true)).toMatchObject(new Boolean(false));
    expect(Temporal.PlainDate.from("2025-01-01")).toMatchObject(
      Temporal.PlainDate.from("2025-01-02"),
    );
    expect(new URL("https://a.example")).toMatchObject(new URL("https://b.example"));
  });
});

describe("toMatchObject with Sets and Maps of values compared by class", () => {
  const str = (value, extra) => Object.assign(new String(value), extra);
  const cyclic = (o) => {
    o.self = o;
    return o;
  };

  test("Dates, RegExps and boxed values as Set members", () => {
    expect(new Set([new Date(0)])).toMatchObject(new Set([new Date(0)]));
    expect(new Set([new Date(0)])).not.toMatchObject(new Set([new Date(1)]));
    expect(new Set([new Date(0)])).toMatchObject(new Set([{}]));
    expect(new Set([{}])).not.toMatchObject(new Set([new Date(0)]));
    // an expected RegExp, Number or Boolean object is a shape without keys
    expect(new Set([/a/])).toMatchObject(new Set([/b/]));
    expect(new Set([{}])).toMatchObject(new Set([/a/]));
    expect(new Set([new Number(1)])).toMatchObject(new Set([new Number(2)]));
    expect(new Set([new Boolean(true)])).toMatchObject(new Set([new Boolean(false)]));
    expect(new Set([new String("ab")])).toMatchObject(new Set([new String("ab")]));
    expect(new Set([new String("a")])).not.toMatchObject(new Set([new String("b")]));
  });

  test("Dates, RegExps and boxed values as Map keys and values", () => {
    expect(new Map([[new Date(0), 1]])).toMatchObject(new Map([[new Date(0), 1]]));
    expect(new Map([[new Date(0), 1]])).not.toMatchObject(new Map([[new Date(1), 1]]));
    expect(new Map([[/a/, 1]])).toMatchObject(new Map([[/b/, 1]]));
    expect(new Map([[new Number(1), 1]])).toMatchObject(new Map([[new Number(2), 1]]));
    expect(new Map([[new Boolean(true), 1]])).toMatchObject(new Map([[new Boolean(false), 1]]));
    expect(new Map([[new String("a"), 1]])).toMatchObject(new Map([[new String("a"), 1]]));
    expect(new Map([[new String("a"), 1]])).not.toMatchObject(new Map([[new String("b"), 1]]));
    expect(new Map([["k", new Date(0)]])).toMatchObject(new Map([["k", new Date(0)]]));
    expect(new Map([["k", new Date(0)]])).not.toMatchObject(new Map([["k", new Date(1)]]));
    expect(new Map([["k", /a/]])).toMatchObject(new Map([["k", /b/]]));
    expect(new Map([["k", new Number(1)]])).toMatchObject(new Map([["k", new Number(2)]]));
    expect(new Map([["k", new Boolean(true)]])).toMatchObject(new Map([["k", new Boolean(false)]]));
    expect(new Map([["k", new String("a")]])).toMatchObject(new Map([["k", new String("a")]]));
    expect(new Map([["k", new String("a")]])).not.toMatchObject(new Map([["k", new String("b")]]));
  });

  test("an expected String object or typed array among members describes its index keys", () => {
    expect(new Set([new String("ab")])).toMatchObject(new Set([new String("a")]));
    expect(new Set([[new String("ab")]])).toMatchObject(new Set([[new String("a")]]));
    expect(new Map([[new String("ab"), 1]])).toMatchObject(new Map([[new String("a"), 1]]));
    expect(new Map([["k", new String("ab")]])).toMatchObject(new Map([["k", new String("a")]]));
    expect(new Set([str("a", { x: 1, y: 2 })])).toMatchObject(new Set([str("a", { x: 1 })]));
    expect(new Set([new Uint8Array([1, 2])])).toMatchObject(new Set([new Uint8Array([1])]));
    expect(new Set([new Uint8Array([1, 2])])).not.toMatchObject(new Set([new Uint8Array([2])]));
    expect(new Map([["k", new Uint8Array([1, 2])]])).toMatchObject(new Map([["k", new Uint8Array([1])]]));
    expect(new Map([[new Uint8Array([1, 2]), 1]])).toMatchObject(new Map([[new Uint8Array([1]), 1]]));
    expect(new Map([[new Uint8Array([1, 2]), 1]])).not.toMatchObject(new Map([[new Uint8Array([2]), 1]]));
    expect(str("a", { x: new String("bc") })).toMatchObject(str("a", { x: new String("b") }));
    expect(str("a", { x: new Uint8Array([1, 2]) })).toMatchObject(str("a", { x: new Uint8Array([1]) }));
    // below a key, and outside any container, they still compare as iterables
    expect(new Set([{ s: new String("ab") }])).not.toMatchObject(new Set([{ s: new String("a") }]));
    expect({ k: new String("ab") }).not.toMatchObject({ k: new String("a") });
    expect({ k: new Uint8Array([1, 2]) }).not.toMatchObject({ k: new Uint8Array([1]) });
    expect(new Uint8Array([1, 2])).not.toMatchObject(new Uint8Array([1]));
  });

  test("the full comparison once a cycle closes compares values by class", () => {
    expect(cyclic({ d: new Date(0) })).toMatchObject(cyclic({ d: new Date(0) }));
    expect(cyclic({ d: new Date(0) })).not.toMatchObject(cyclic({ d: new Date(1) }));
    expect(cyclic({ r: /a/ })).toMatchObject(cyclic({ r: /a/ }));
    expect(cyclic({ r: /a/ })).not.toMatchObject(cyclic({ r: /b/ }));
    expect(cyclic({ n: new Number(1) })).not.toMatchObject(cyclic({ n: new Number(2) }));
    expect(cyclic({ n: new Boolean(true) })).not.toMatchObject(cyclic({ n: new Boolean(false) }));
    expect(cyclic({ s: new String("a") })).toMatchObject(cyclic({ s: new String("a") }));
    expect(cyclic({ s: new String("a") })).not.toMatchObject(cyclic({ s: new String("b") }));
    expect(cyclic({ n: new Number(1), d: new Date(0) })).not.toMatchObject(cyclic({ n: new Number(1) }));
    expect(cyclic({ s: new Set([new Date(0)]) })).toMatchObject(cyclic({ s: new Set([new Date(0)]) }));
    expect(cyclic({ s: new Set([{ a: 1, b: 2 }]) })).not.toMatchObject(cyclic({ s: new Set([{ a: 1 }]) }));
  });

  test("Sets and Maps beside Dates and inside String objects keep the subset rule", () => {
    expect({ d: new Date(0), s: new Set([{ a: 1, b: 2 }]) }).toMatchObject({ d: new Date(0), s: new Set([{ a: 1 }]) });
    expect({ d: new Date(0), s: new Set([{ a: 1, b: 2 }]) }).not.toMatchObject({ d: new Date(1), s: new Set([{ a: 1 }]) });
    expect(str("a", { x: new Set([{ a: 1, b: 2 }]) })).toMatchObject(str("a", { x: new Set([{ a: 1 }]) }));
    expect(str("a", { x: new Map([["k", { a: 1, b: 2 }]]) })).toMatchObject(str("a", { x: new Map([["k", { a: 1 }]]) }));
    expect(str("a", { x: new Set([1, 2]) })).not.toMatchObject(str("a", { x: new Set([1]) }));
    expect(new Set([str("a", { x: { a: 1, b: 2 } })])).toMatchObject(new Set([str("a", { x: { a: 1 } })]));
    expect(new Map([[new Date(0), { a: 1, b: 2 }]])).toMatchObject(new Map([[new Date(0), { a: 1 }]]));
    expect({ n: new Number(1) }).not.toMatchObject({ n: new Set() });
    expect({ r: /a/ }).not.toMatchObject({ r: new Set() });
  });

  test("a cycle through a Set or Map closes as in Vitest wherever the container sits", () => {
    // each member points back at its container through a key
    const set = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.s = s;
      return s;
    };
    const map = (extra) => {
      const value = extra ? { x: 1, extra: 2 } : { x: 1 };
      const m = new Map([["k", value]]);
      value.m = m;
      return m;
    };
    // reached through a key, the container's pair is forgotten at the member's key, so the cycle closes on the
    // container as a shape and compares in full
    expect({ k: set(true) }).not.toMatchObject({ k: set(false) });
    expect({ k: [set(true)] }).not.toMatchObject({ k: [set(false)] });
    expect({ k: [set(false)] }).toMatchObject({ k: [set(false)] });
    expect({ k: [map(true)] }).not.toMatchObject({ k: [map(false)] });
    expect({ k: [[set(true)]] }).not.toMatchObject({ k: [[set(false)]] });
    expect({ k: new Set([[set(true)]]) }).not.toMatchObject({ k: new Set([[set(false)]]) });
    // reached before any key, the container's pair is kept and closes the cycle as equal
    expect(set(true)).toMatchObject(set(false));
    expect([set(true)]).toMatchObject([set(false)]);
    expect(new Set([[set(true)]])).toMatchObject(new Set([[set(false)]]));
    expect(new Set([set(true)])).toMatchObject(new Set([set(false)]));
    // the same with a member that reaches its container two keys down
    const deep = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.o = { s };
      return s;
    };
    expect(deep(true)).toMatchObject(deep(false));
    expect({ k: deep(true) }).not.toMatchObject({ k: deep(false) });
    expect({ k: [deep(true)] }).not.toMatchObject({ k: [deep(false)] });
  });

  test("a shape walk that begins at a member keeps no shape object from outside it", () => {
    // the member points at itself through a Set; the shape unrolls that Set twice and ends in an empty shape
    const member = () => {
      const m = {};
      m.k = new Set([m]);
      return m;
    };
    const shape = () => ({ k: new Set([{ k: new Set([{}]) }]) });
    expect(new Set([member()])).not.toMatchObject(new Set([shape()]));
    expect(new Map([["x", member()]])).not.toMatchObject(new Map([["x", shape()]]));
    expect([member()]).toMatchObject([shape()]);
    expect({ r: member() }).toMatchObject({ r: shape() });
    // a cycle that closes inside a member's walk is compared in full, and its Set and Map members still as shapes
    const withSet = (extra) => cyclic({ s: new Set([extra ? { a: 1, b: 2 } : { a: 1 }]) });
    const withMap = (extra) => cyclic({ m: new Map([["k", extra ? { a: 1, b: 2 } : { a: 1 }]]) });
    const deepSet = (extra) => cyclic({ s: new Set([{ a: 1, o: extra ? { z: 1, y: 2 } : { z: 1 } }]) });
    expect(new Set([withSet(true)])).toMatchObject(new Set([withSet(false)]));
    expect(new Set([withMap(true)])).toMatchObject(new Set([withMap(false)]));
    expect(new Set([deepSet(true)])).toMatchObject(new Set([deepSet(false)]));
    expect(new Set([withSet(false)])).toMatchObject(new Set([withSet(false)]));
    expect({ r: withSet(true) }).not.toMatchObject({ r: withSet(false) });
    expect(withSet(true)).not.toMatchObject(withSet(false));
    expect([withSet(true)]).not.toMatchObject([withSet(false)]);
    // a String object, and a Map inside an array, on such a cycle keep the member rule too
    const withStr = (x, text = "a") => cyclic({ s: str(text, { x }) });
    expect(new Set([withStr({ p: 1, q: 2 })])).toMatchObject(new Set([withStr({ p: 1 })]));
    expect(new Set([withStr({ p: 1, q: 2 })])).not.toMatchObject(new Set([withStr({ p: 2 })]));
    expect(new Set([withStr({ p: 1 })])).not.toMatchObject(new Set([withStr({ p: 1 }, "b")]));
    expect({ r: withStr({ p: 1, q: 2 }) }).not.toMatchObject({ r: withStr({ p: 1 }) });
    const withMapList = (extra) => cyclic({ l: [new Map([["k", extra ? { a: 1, b: 2 } : { a: 1 }]])] });
    expect(new Set([withMapList(true)])).toMatchObject(new Set([withMapList(false)]));
    expect({ r: withMapList(true) }).not.toMatchObject({ r: withMapList(false) });
  });

  test("a match is not carried to a path where the same pair closes a cycle", () => {
    // M sits in both Sets, so it matches unwalked, as in Vitest, and the cycle back to A through it stays unseen there
    const sharedMember = (firstKey) => {
      const E = {};
      const A = {};
      const M = { k2: E };
      A.k = new Set([M]);
      E.a = A;
      const r1 = { a: { k: new Set([M]), extra: 1 } };
      const second = { k: new Set([{ k2: r1 }]) };
      return firstKey ? [{ first: r1, second }, { first: E, second: A }] : [{ second, first: r1 }, { second: A, first: E }];
    };
    const [received, expected] = sharedMember(true);
    expect(received).not.toMatchObject(expected);
    const [receivedSwapped, expectedSwapped] = sharedMember(false);
    expect(receivedSwapped).not.toMatchObject(expectedSwapped);
    // the same holds for an array both sides hold, which matches unwalked, as Vitest's eq answers Object.is first
    const sharedArray = () => {
      const E = {};
      const A = {};
      const L = [{ k2: E }];
      A.k = L;
      E.a = A;
      const r1 = { a: { k: L, extra: 1 } };
      return [{ first: r1, second: { k: [{ k2: r1 }] } }, { first: E, second: A }];
    };
    const [arrayReceived, arrayExpected] = sharedArray();
    expect(arrayReceived).not.toMatchObject(arrayExpected);
    const self = [];
    self.push(self);
    expect({ w: self }).toMatchObject({ w: [self] });
    const E = {};
    const A = {};
    const K = { k2: E };
    A.m = new Map([[K, 1]]);
    E.a = A;
    const r1 = { a: { m: new Map([[K, 1]]), extra: 1 } };
    expect({ first: r1, second: { m: new Map([[{ k2: r1 }, 1]]) } }).not.toMatchObject({ first: E, second: A });
    // a container met first as an element and then under a key closes its cycle on the key's shape the second time
    const set = (extra) => {
      const member = extra ? { x: 1, extra: 2 } : { x: 1 };
      const s = new Set([member]);
      member.s = s;
      return s;
    };
    const map = (extra) => {
      const value = extra ? { x: 1, extra: 2 } : { x: 1 };
      const m = new Map([["k", value]]);
      value.m = m;
      return m;
    };
    const text = (extra) => {
      const s = new String("a");
      s.e = extra ? { x: 1, extra: 2, back: s } : { x: 1, back: s };
      return s;
    };
    for (const make of [set, map, text]) {
      const s1 = make(true);
      const s2 = make(false);
      expect([s1, { k: s1 }]).not.toMatchObject([s2, { k: s2 }]);
      const e1 = make(false);
      expect([e1, { k: e1 }]).toMatchObject([s2, { k: s2 }]);
    }
    // a pair that matched with no container under comparison does not match where its container is paired with
    // another one: below the Set compared first, a.s meets X again beside a different expected Set
    const a = {};
    const X = new Set([{ inner: a }]);
    a.s = X;
    const b = { s: new Set([{}]) };
    const Y = new Set([{ inner: b }]);
    expect({ p: a }).toMatchObject({ p: b });
    expect([{ p: a }, X]).not.toMatchObject([{ p: b }, Y]);
  });

  test("every expected member is tried, so a getter on a later one runs", () => {
    class Boom extends Error {}
    const boom = {
      get a() {
        throw new Boom("boom");
      },
    };
    expect(() => expect(new Set([{ a: 1 }, { a: 1, z: 1 }])).toMatchObject(new Set([{ a: 1 }, boom]))).toThrow(Boom);
  });

  test("every expected Map entry is tried, so a getter on a later one's value runs", () => {
    class Boom extends Error {}
    const boom = {
      get a() {
        throw new Boom("boom");
      },
    };
    // the received keys are not in the expected Map, so each received entry is matched against every expected one
    expect(() =>
      expect(new Map([[{}, { a: 1, z: 1 }], [{}, { a: 1 }]])).toMatchObject(new Map([[{}, { a: 1 }], [{}, boom]])),
    ).toThrow(Boom);
  });

  test("a String object or array met again is paired on the received side", () => {
    const self = () => cyclic(new String("a"));
    const ring = () => {
      const a = new String("a");
      const b = new String("a");
      const c = new String("a");
      a.self = b;
      b.self = c;
      c.self = a;
      return a;
    };
    expect(self()).not.toMatchObject(ring());
    expect(ring()).toMatchObject(self());
    expect(new Set([self()])).not.toMatchObject(new Set([ring()]));
    // Vitest overflows the stack building the diff of the positive form, so only the negated one is asserted
    const one = () => {
      const a = [];
      a.push(a);
      return a;
    };
    const two = () => {
      const b1 = [];
      b1.push([b1]);
      return b1;
    };
    expect(new Set([two()])).not.toMatchObject(new Set([one()]));
  });

  test("a shape that shares one object under many keys is matched once per pair", () => {
    // 2^24 paths through 25 objects: walking every path would outlast the file's time limit
    const objects = (extra) => Array.from({ length: 24 }).reduce((e) => ({ x: e, y: e }), extra ? { v: 1, w: 2 } : { v: 1 });
    const arrays = () => Array.from({ length: 24 }).reduce((e) => [e, e], [1]);
    expect(objects(true)).toMatchObject(objects(false));
    expect(objects(false)).not.toMatchObject(objects(true));
    expect(arrays()).toMatchObject(arrays());
    const shared = objects(true);
    expect(shared).toMatchObject(shared);
    // a Set, a Map or a String object below the shared object keeps the walk once per pair
    const withLeaf = (leaf) => Array.from({ length: 24 }).reduce((e) => ({ x: e, y: e }), leaf());
    expect(withLeaf(() => ({ s: new Set([{ a: 1, b: 2 }]) }))).toMatchObject(withLeaf(() => ({ s: new Set([{ a: 1 }]) })));
    expect(withLeaf(() => new Map([["k", { a: 1, b: 2 }]]))).toMatchObject(withLeaf(() => new Map([["k", { a: 1 }]])));
    expect(withLeaf(() => ({ t: new String("ab") }))).toMatchObject(withLeaf(() => ({ t: new String("ab") })));
    expect(withLeaf(() => new Set([1, 2]))).not.toMatchObject(withLeaf(() => new Set([1])));
    // and the shared object inside a Set or Map member is matched once per pair as well
    expect(new Set([objects(true)])).toMatchObject(new Set([objects(false)]));
    expect(new Map([["k", objects(true)]])).toMatchObject(new Map([["k", objects(false)]]));
    expect([new Set([objects(true)])]).toMatchObject([new Set([objects(false)])]);
    expect(new Set([objects(false)])).not.toMatchObject(new Set([objects(true)]));
  });

  test("a pair matched where a cycle closed is matched again where it closes elsewhere", () => {
    // an array that holds itself and an object pointing back at it; Vitest overflows the stack building the diff
    // here (docs/testing-api.md), and its comparison answers no match for the extra key
    const ring = (extra) => {
      const arr = [];
      arr.push(arr, extra ? { c: arr, b: 0 } : { c: arr });
      return arr;
    };
    expect(ring(true)).not.toMatchObject(ring(false));
    expect({ k: ring(true) }).not.toMatchObject({ k: ring(false) });
    expect(ring(false)).toMatchObject(ring(false));
  });
});

describe("toMatchObject compares two arrays with toEqual's key step, as Vitest does", () => {
  class Boom extends Error {}
  const throwingAt = (list, i) =>
    Object.defineProperty(list, String(i), {
      get() {
        throw new Boom("read");
      },
    });

  test("a received element's getter runs after an earlier element already differs", () => {
    expect(() => expect({ l: throwingAt([0, 0], 1) }).not.toMatchObject({ l: [9, 2] })).toThrow(Boom);
  });

  test("an expected element's getter runs after an earlier element already differs", () => {
    expect(() => expect({ l: [9, 2] }).not.toMatchObject({ l: throwingAt([0, 0], 1) })).toThrow(Boom);
  });

  test("the received elements are still read before the expected ones", () => {
    class Received extends Error {}
    const received = Object.defineProperty([0], "0", {
      get() {
        throw new Received("read");
      },
    });
    expect(() => expect({ l: received }).toMatchObject({ l: throwingAt([0], 0) })).toThrow(Received);
  });

  test("an undefined element is not matched by a matcher where a cycle of the shape closes", () => {
    const shape = {};
    shape.self = shape;
    shape.l = [expect.not.stringContaining("z")];
    const inner2 = { l: [undefined] };
    inner2.self = inner2;
    const inner = { self: inner2, l: ["a"] };
    expect({ self: inner, l: ["a"] }).not.toMatchObject(shape);
  });

  test("a shape key holding a matcher is still asked about a received key holding undefined", () => {
    expect({ a: undefined }).toMatchObject({ a: expect.toBeOneOf([undefined, 1]) });
    expect([{ a: undefined }]).toMatchObject([{ a: expect.toBeOneOf([undefined, 1]) }]);
  });
});

describe("toMatchObject with matchers whose samples hold themselves", () => {
  test("two arrayContaining matchers are equal", () => {
    expect({ k: arrayHolding() }).toMatchObject({ k: arrayHolding() });
    expect([arrayHolding()]).toMatchObject([arrayHolding()]);
  });

  test("two objectContaining matchers are equal", () => {
    expect({ k: objectHolding() }).toMatchObject({ k: objectHolding() });
  });

  // Vitest's comparison finds this pair, and the cycles of length one and two below, unequal too, but its
  // toMatchObject then overflows the stack building the subset it prints
  test("two of different polarity are not equal", () => {
    expect({ k: arrayHolding() }).not.toMatchObject({ k: arrayHolding(expect.not) });
  });

  test("two cycles of length two are equal", () => {
    expect({ k: lengthTwo() }).toMatchObject({ k: lengthTwo() });
  });

  test("cycles of length one and two are not equal", () => {
    expect({ k: arrayHolding() }).not.toMatchObject({ k: lengthTwo() });
  });
});

// Vitest compares two matchers under toMatchObject as a subset, each key in a fresh equals, and passes both of these
describe("toMatchObject compares two matchers' samples in full", () => {
  test("a sample with one more key does not match", () => {
    expect({ k: expect.objectContaining({ a: 1, b: 2 }) }).not.toMatchObject({ k: expect.objectContaining({ a: 1 }) });
  });

  test("a matcher met again beside a different partner does not match", () => {
    const A = { m: null }, D = { m: null }, C = { m: null }, B = { m: null };
    A.m = expect.objectContaining({ back: A });
    D.m = A.m;
    C.m = expect.objectContaining({ back: D });
    B.m = expect.objectContaining({ back: C });
    expect(A).not.toMatchObject(B);
  });
});

describe("toMatchObject with symbol keys, as Vitest compares them", () => {
  const s = Symbol("s");

  test("a shape's symbol keys are not compared", () => {
    expect({ a: { [s]: 1 } }).toMatchObject({ a: { [s]: 2 } });
  });

  test("a received array's symbol keys count against an expected array", () => {
    expect(Object.assign([1], { [s]: 1 })).not.toMatchObject([1]);
  });

  test("a received error's symbol key that the expected error lacks is allowed", () => {
    expect(Object.assign(new Error("e"), { [s]: 1 })).toMatchObject(new Error("e"));
  });
});

describe("toMatchObject with an expected error matches the received error's keys as a shape, as Vitest does", () => {
  const withKeys = (message, keys) => Object.assign(new Error(message), keys);

  test("a received key that the expected error lacks is allowed", () => {
    expect(withKeys("e", { x: 1 })).toMatchObject(new Error("e"));
  });

  test("an expected key that the received error lacks does not match", () => {
    expect(new Error("e")).not.toMatchObject(withKeys("e", { x: 1 }));
  });

  test("a key's value is matched as a shape", () => {
    expect(withKeys("e", { x: { a: 1, b: 2 } })).toMatchObject(withKeys("e", { x: { a: 1 } }));
    expect(withKeys("e", { x: { a: 1 } })).not.toMatchObject(withKeys("e", { x: { a: 2 } }));
  });

  test("the message, the name and the class must still match", () => {
    expect(new Error("e")).not.toMatchObject(new Error("f"));
    expect(new TypeError("e")).not.toMatchObject(new Error("e"));
  });

  test("an expected cause is matched as a shape", () => {
    expect(new Error("e", { cause: { a: 1, b: 2 } })).toMatchObject(new Error("e", { cause: { a: 1 } }));
    expect(new Error("e")).not.toMatchObject(new Error("e", { cause: { a: 1 } }));
  });

  test("an AggregateError's errors are matched as shapes", () => {
    expect(new AggregateError([{ a: 1, b: 2 }], "m")).toMatchObject(new AggregateError([{ a: 1 }], "m"));
  });

  test("an error below a key or in an array is matched the same way", () => {
    expect({ k: withKeys("e", { x: 1 }) }).toMatchObject({ k: new Error("e") });
    expect([withKeys("e", { x: 1 })]).toMatchObject([new Error("e")]);
  });

  test("an error matches itself, whatever its name, message or getters", () => {
    const named = Object.defineProperty(new Error("m"), "name", { value: NaN });
    const told = Object.defineProperty(new Error("m"), "message", { value: NaN });
    let n = 0;
    const counting = Object.defineProperty(new Error("m"), "count", { get: () => ++n, enumerable: true });
    expect(named).toMatchObject(named);
    expect(told).toMatchObject(told);
    expect(counting).toMatchObject(counting);
    expect({ e: counting }).toMatchObject({ e: counting });
  });

  test("the name and the message are compared by ===", () => {
    const named = (name) => Object.defineProperty(new Error("e"), "name", { value: name });
    const told = (message) => Object.defineProperty(new Error("e"), "message", { value: message });
    expect(named({ a: 1 })).not.toMatchObject(named({ a: 1 }));
    expect(told(NaN)).not.toMatchObject(told(NaN));
  });

  test("a DOMException does not match an Error of the same name and message", () => {
    expect(new DOMException("e", "Error")).not.toMatchObject(new Error("e"));
    expect(new Error("e")).not.toMatchObject(new DOMException("e", "Error"));
  });
});

describe("toMatchObject with errors whose cause or errors hold themselves, as Vitest compares them", () => {
  const selfCaused = (message) => {
    const e = new Error(message);
    e.cause = e;
    return e;
  };

  test("an error that is its own cause matches itself and a twin", () => {
    const a = selfCaused("e");
    expect(a).toMatchObject(a);
    expect(a).toMatchObject(selfCaused("e"));
    expect(a).not.toMatchObject(selfCaused("f"));
  });

  test("two errors that are each other's cause match a twin pair", () => {
    const pair = () => {
      const first = new Error("m");
      const second = new Error("m");
      first.cause = second;
      second.cause = first;
      return first;
    };
    expect(pair()).toMatchObject(pair());
  });

  test("an AggregateError that lists itself ends the walk and matches a twin", () => {
    const listed = () => {
      const e = new AggregateError([], "g");
      e.errors.push(e);
      return e;
    };
    expect(listed()).toMatchObject(listed());
  });

  test("a self-caused error below a key or in an array matches a twin", () => {
    expect({ e: selfCaused("e") }).toMatchObject({ e: selfCaused("e") });
    expect([selfCaused("e")]).toMatchObject([selfCaused("e")]);
  });

  test("a self-caused error with a key of its own does not match a twin without it, either way", () => {
    const keyed = Object.assign(selfCaused("e"), { x: 1 });
    expect(keyed).not.toMatchObject(selfCaused("e"));
    expect(selfCaused("e")).not.toMatchObject(keyed);
  });
});

describe("toMatchObject counts only an array's own indices, as Vitest does", () => {
  test("a hole stays a hole when the prototype holds its index", () => {
    const indexedPrototype = Object.assign(Object.create(Array.prototype), { 0: 1 });
    expect(Object.setPrototypeOf([, 2], indexedPrototype)).not.toMatchObject([1, 2]);
  });

  test("an index on Object.prototype is no element, even after a comparison that found none there", () => {
    // twenty elements, past the short-array check, so the prototype walk decides
    const long = Array.from({ length: 20 }, (_, i) => i);
    const holey = long.slice();
    delete holey[0];
    long[0] = 1;
    expect(long).toEqual(long.slice());
    // the prototype's value is the element's, so only counting the hole as no element tells them apart
    Object.prototype[0] = 1;
    try {
      expect(holey).not.toMatchObject(long);
    } finally {
      delete Object.prototype[0];
    }
  });
});

describe("toMatchObject with two typed arrays matches their entries as shapes, as Vitest does", () => {
  const typed = (keys) => Object.assign(new Uint8Array([1]), keys);

  test("an entry's object describes a subset of the received one", () => {
    expect(typed({ a: { x: 1, y: 2 } })).toMatchObject(typed({ a: { x: 1 } }));
  });

  test("an entry's object below a key describes a subset too", () => {
    expect({ k: typed({ a: { x: 1, y: 2 } }) }).toMatchObject({ k: typed({ a: { x: 1 } }) });
  });

  test("the entries must still be as many", () => {
    expect(typed({ a: 1, b: 2 })).not.toMatchObject(typed({ a: 1 }));
  });

  test("the elements must still be equal", () => {
    expect(new Uint8Array([1, 2])).not.toMatchObject(new Uint8Array([1, 3]));
  });

  test("a typed array of another kind does not match", () => {
    expect(new Uint8Array([1])).not.toMatchObject(new Int8Array([1]));
  });

  test("a typed array subclass does not match its base class", () => {
    class Bytes extends Uint8Array {}
    expect(new Bytes([1])).not.toMatchObject(new Uint8Array([1]));
    expect(new Uint8Array([1])).not.toMatchObject(new Bytes([1]));
  });

  test("an own constructor tells two typed arrays of one kind apart", () => {
    const relabelled = () => Object.defineProperty(new Uint8Array([1]), "constructor", { value: Int8Array });
    expect(relabelled()).not.toMatchObject(new Uint8Array([1]));
    expect(new Uint8Array([1])).not.toMatchObject(relabelled());
    expect(relabelled()).toMatchObject(relabelled());
  });

  test("the received entries are listed after its iterator has run", () => {
    const pair = () => {
      const a = new Uint8Array([1]), b = new Uint8Array([1]);
      Object.defineProperty(a, Symbol.iterator, { value: ({ *values() { a.x = 1; b.x = 1; yield 1; } }).values });
      return [a, b];
    };
    const [a, b] = pair();
    expect(a).toMatchObject(b);
    const [c, d] = pair();
    expect({ k: c }).toMatchObject({ k: d });
  });

  test("a constructor getter that installs an iterator has it used", () => {
    const relabel = () => {
      const a = new Uint8Array([1]);
      Object.defineProperty(a, "constructor", {
        get() { a[0] = 2; a[Symbol.iterator] = ({ *values() { a[0] = 1; yield 1; } }).values; return Uint8Array; },
      });
      return a;
    };
    expect(relabel()).toMatchObject(new Uint8Array([1]));
    expect({ k: relabel() }).toMatchObject({ k: new Uint8Array([1]) });
  });
});

// Vitest's objectContaining and arrayContaining compare with the testers they are handed, and toMatchObject hands
// them subsetEquality: equals(sample, received, [iterableEquality, subsetEquality]) takes the received value as the
// subset of the sample's
describe("toMatchObject hands objectContaining and arrayContaining its subset rule, as Vitest does", () => {
  const s = Symbol("s");

  test("an arrayContaining sample item may hold keys the received element lacks", () => {
    expect({ p: [{ a: 1 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1, b: 2 }]) });
    expect([{ a: 1 }]).toMatchObject(expect.arrayContaining([{ a: 1, b: 2 }]));
  });

  test("a received element with a key the sample item lacks does not match", () => {
    expect({ p: [{ a: 1, b: 2 }] }).not.toMatchObject({ p: expect.arrayContaining([{ a: 1 }]) });
    expect([{ a: 1, b: 2 }]).not.toMatchObject(expect.arrayContaining([{ a: 1 }]));
  });

  test("an objectContaining sample value may hold keys the received value lacks", () => {
    expect({ p: { q: { a: 1 } } }).toMatchObject({ p: expect.objectContaining({ q: { a: 1, b: 2 } }) });
    expect({ p: { q: { a: 1, b: 2 } } }).not.toMatchObject({ p: expect.objectContaining({ q: { a: 1 } }) });
  });

  test("the received value's symbol keys are not compared there", () => {
    expect({ p: [{ a: 1, [s]: 2 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1 }]) });
    expect({ p: [{ a: 1, [s]: 2 }] }).toMatchObject({ p: expect.arrayContaining([{ a: 1, [s]: 3 }]) });
    expect({ p: { q: { a: 1, [s]: 2 } } }).toMatchObject({ p: expect.objectContaining({ q: { a: 1 } }) });
    expect({ p: { q: { [s]: 1 } } }).toMatchObject({ p: expect.objectContaining({ q: { [s]: 2 } }) });
  });

  test("objectContaining's own keys, symbols among them, still compare", () => {
    expect({ p: { q: 1, [s]: 1 } }).not.toMatchObject({ p: expect.objectContaining({ q: 1, [s]: 2 }) });
  });

  test("the inverse matchers invert the subset rule's answer", () => {
    expect({ p: [{ a: 1 }] }).not.toMatchObject({ p: expect.not.arrayContaining([{ a: 1, b: 2 }]) });
    expect({ p: { q: { a: 1 } } }).not.toMatchObject({ p: expect.not.objectContaining({ q: { a: 1, b: 2 } }) });
    expect({ p: [{ a: 1, [s]: 2 }] }).not.toMatchObject({ p: expect.not.arrayContaining([{ a: 1 }]) });
  });

  test("an error in a sample matches the received error's keys as a shape", () => {
    expect({ p: [new Error("e")] }).toMatchObject({ p: expect.arrayContaining([Object.assign(new Error("e"), { a: 1 })]) });
  });

  test("a matcher that is a Set member keeps the subset rule", () => {
    expect({ p: new Set([[{ a: 1 }]]) }).toMatchObject({ p: new Set([expect.arrayContaining([{ a: 1, b: 2 }])]) });
  });

  test("toBeOneOf keeps its fresh .toEqual() comparison", () => {
    expect({ p: { a: 1 } }).not.toMatchObject({ p: expect.toBeOneOf([{ a: 1, b: 2 }]) });
    expect({ p: { a: 1, b: 2 } }).not.toMatchObject({ p: expect.toBeOneOf([{ a: 1 }]) });
  });

  test("under .toEqual() the matchers keep the full comparison", () => {
    expect([{ a: 1 }]).not.toEqual(expect.arrayContaining([{ a: 1, b: 2 }]));
    expect([{ a: 1, [s]: 2 }]).not.toEqual(expect.arrayContaining([{ a: 1 }]));
  });

  // Vitest's comparison starts again at the matcher each time and overflows its stack on these
  test("a sample that leads back to its matcher ends the walk", () => {
    const o = {};
    const received = [o];
    o.p = received;
    const item = {};
    const m = expect.arrayContaining([item]);
    item.p = m;
    expect(received).toMatchObject(m);
    expect({ x: received }).toMatchObject({ x: m });
    const self = {};
    self.p = self;
    const value = {};
    const n = expect.objectContaining({ p: value });
    value.p = n;
    expect(self).toMatchObject(n);
  });
});

describe("toMatchObject compares arrays as Vitest's eq does", () => {
  const tagged = () => Object.defineProperty([1], Symbol.toStringTag, { value: "X" });
  const named = () => Object.assign([1], { x: 1 });

  test("two arrays whose Object.prototype.toString classes differ never match", () => {
    expect(tagged()).not.toMatchObject([1]);
    expect([1]).not.toMatchObject(tagged());
    expect({ a: tagged() }).not.toMatchObject({ a: [1] });
    expect(tagged()).not.toEqual([1]);
  });

  test("a named key on either side makes two arrays differ", () => {
    expect(named()).not.toMatchObject([1]);
    expect([1]).not.toMatchObject(named());
    expect({ a: named() }).not.toMatchObject({ a: [1] });
  });

  test("named keys present on both sides compare their values as shapes", () => {
    expect(named()).toMatchObject(named());
    expect(Object.assign([1], { x: { a: 1, b: 2 } })).toMatchObject(Object.assign([1], { x: { a: 1 } }));
  });
});

describe("toMatchObject takes any expected value, as Vitest does", () => {
  test("an identical primitive matches", () => {
    expect(5).toMatchObject(5);
    expect("a").toMatchObject("a");
    expect(null).toMatchObject(null);
    expect(undefined).toMatchObject(undefined);
  });

  test("a different value does not", () => {
    expect(5).not.toMatchObject(6);
    expect({}).not.toMatchObject(5);
    expect(new Number(5)).not.toMatchObject(5);
  });

  test("a negated match of a primitive fails with its message", () => {
    expect(() => expect(5).not.toMatchObject(5)).toThrow(Error);
    expect(() => expect(5).not.toMatchObject(5)).toThrow(expect.objectContaining({ message: "Expected 5 not to match object 5" }));
  });
});

describe("toMatchObject compares two iterables as Vitest's iterableEquality does", () => {
  const iterable = (xs) => ({ *[Symbol.iterator]() { yield* xs; } });
  class SubSet extends Set {}

  test("a Set whose iterator was removed compares by its class and own keys", () => {
    const noIterator = (c) => Object.defineProperty(c, Symbol.iterator, { value: undefined });
    expect(noIterator(new Set([1]))).toMatchObject(noIterator(new Set([2])));
    expect({ s: noIterator(new Set([1])) }).toMatchObject({ s: noIterator(new Set([2])) });
  });

  test("a Set whose tag was changed compares in order", () => {
    const tagged = (c) => Object.defineProperty(c, Symbol.toStringTag, { value: "X" });
    expect(tagged(new Set([1, 2]))).not.toMatchObject(new Set([2, 1]));
    expect(tagged(new Set([{ a: 1, b: 2 }]))).toMatchObject(new Set([{ a: 1 }]));
  });

  test("their constructors must match", () => {
    expect(new SubSet([1])).not.toMatchObject(new Set([1]));
    expect(new Set([1])).not.toMatchObject(iterable([1]));
  });

  test("what they yield is compared in order, each value as a shape", () => {
    expect(iterable([{ a: 1, b: 2 }])).toMatchObject(iterable([{ a: 1 }]));
    expect(iterable([1])).not.toMatchObject(iterable([2]));
    expect(new URLSearchParams("a=1")).not.toMatchObject(new URLSearchParams("a=2"));
  });

  test("a typed array without an iterator is a shape of its keys", () => {
    const noIterator = (a) => Object.defineProperty(a, Symbol.iterator, { value: undefined });
    expect(noIterator(Object.assign(new Uint8Array([1]), { a: { x: 1, y: 2 } }))).toMatchObject(
      noIterator(Object.assign(new Uint8Array([1]), { a: { x: 1 } })),
    );
    expect(noIterator(new Uint8Array([1, 2]))).toMatchObject(noIterator(new Uint8Array([1])));
  });
});
