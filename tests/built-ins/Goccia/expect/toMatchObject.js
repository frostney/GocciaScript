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
    // no vitest verdict to copy. Only its top-level array walk lacks the cycle
    // guard: the same cyclic array nested one level inside an object matches
    // cleanly, as do cyclic objects, Sets and Maps.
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

  test("requires full equality for expected Sets and Maps", () => {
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
